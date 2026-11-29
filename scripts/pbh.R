# Radar Comercial RMBH - Obras privadas de Belo Horizonte (projetos licenciados da PBH)
# Fonte: dados.pbh.gov.br, dataset "projeto-edificacao-licenciado" (CSV mensal).
# Compara o arquivo mais recente com o anterior, classifica o estagio de cada obra
# e grava data/obras_pbh.csv. Roda no GitHub Actions 1x por mes.

suppressPackageStartupMessages({ library(readr); library(dplyr); library(jsonlite); library(lubridate) })

dir.create("tmp", showWarnings = FALSE); dir.create("data", showWarnings = FALSE)
API <- "https://ckan.pbh.gov.br/api/3/action/package_show?id=projeto-edificacao-licenciado"

pkg <- fromJSON(API)
if (!isTRUE(pkg$success)) stop("CKAN da PBH nao respondeu")
res <- pkg$result$resources
res <- res[grepl("^[0-9]{8}", res$name) & toupper(res$format) == "CSV", ]
res <- res[order(substr(res$name, 1, 8)), ]
if (nrow(res) < 2) stop("Menos de 2 arquivos mensais na PBH")
atual <- tail(res, 1); anterior <- res[nrow(res) - 1, ]
cat("Arquivo atual:", atual$name, "| anterior:", anterior$name, "\n")

# Le pela API oficial (datastore) do CKAN da PBH, em paginas, sem a coluna GEOMETRIA
CAMPOS <- c("ID_PROJETO_EDIFICACOES","NUMERO_PROCESSO","TITULO_PROJETO","TIPO","SITUACAO_PROJETO",
  "NUM_ULTIMO_ALVARA","DT_EMISSAO_ALVARA_CONSTRUCAO","DT_VALIDADE_ULTIMO_ALVARA",
  "DATA_COMUNICADO_INICIO_OBRA","DATA_ULTIMA_BAIXA","TIPO_ULTIMA_BAIXA","ENDERECO","LOTE_PROJETO",
  "USO_GERAL","QTD_UND_RESIDENCIAL","QTD_UND_NAO_RESIDENCIAL","AREA_CONSTRUIDA","DATA_APROVACAO",
  "QTDE_PAVIMENTOS")
ler <- function(rid) {
  base <- "https://ckan.pbh.gov.br/api/3/action/datastore_search"
  pag <- 32000; off <- 0; partes <- list(); total <- NA
  repeat {
    url <- sprintf("%s?resource_id=%s&limit=%d&offset=%d&fields=%s", base, rid, pag, off,
                   paste(CAMPOS, collapse = ","))
    r <- NULL
    for (t in 1:5) { r <- tryCatch(fromJSON(url), error = function(e) NULL); if (!is.null(r)) break; Sys.sleep(20 * t) }
    if (is.null(r) || !isTRUE(r$success)) stop("API da PBH falhou: ", rid)
    total <- r$result$total
    d <- as_tibble(r$result$records)
    if (nrow(d) == 0) break
    partes[[length(partes) + 1]] <- mutate(d, across(everything(), as.character))
    off <- off + pag
    if (off >= total) break
  }
  d <- bind_rows(partes)
  cat(rid, ": registros lidos", nrow(d), "de", total, "\n")
  if (nrow(d) == 0 || nrow(d) != total) stop("Leitura incompleta da PBH: tratar como falha")
  d
}

a <- ler(atual$id)
b <- ler(anterior$id)

dt <- function(x) { d <- as.Date(parse_date_time(x, orders = c("dmy HMS", "dmy", "ymd HMS", "ymd"), quiet = TRUE))
  d[!is.na(d) & (d > Sys.Date() + 3650 | d < as.Date("1950-01-01"))] <- NA  # datas impossiveis na base da PBH
  d }
num <- function(x) suppressWarnings(as.numeric(gsub(",", ".", x)))
col <- function(d, n) if (n %in% names(d)) d[[n]] else rep(NA_character_, nrow(d))

hoje <- Sys.Date()
obras <- tibble(
  id = col(a, "ID_PROJETO_EDIFICACOES"), processo = col(a, "NUMERO_PROCESSO"),
  titulo = col(a, "TITULO_PROJETO"), tipo = col(a, "TIPO"),
  sit_projeto = col(a, "SITUACAO_PROJETO"), alvara = col(a, "NUM_ULTIMO_ALVARA"),
  dt_alvara = dt(col(a, "DT_EMISSAO_ALVARA_CONSTRUCAO")),
  dt_validade = dt(col(a, "DT_VALIDADE_ULTIMO_ALVARA")),
  dt_inicio = dt(col(a, "DATA_COMUNICADO_INICIO_OBRA")),
  dt_baixa = dt(col(a, "DATA_ULTIMA_BAIXA")), tipo_baixa = col(a, "TIPO_ULTIMA_BAIXA"),
  endereco = coalesce(col(a, "ENDERECO"), col(a, "LOTE_PROJETO")), uso = col(a, "USO_GERAL"),
  und_res = num(col(a, "QTD_UND_RESIDENCIAL")), und_nres = num(col(a, "QTD_UND_NAO_RESIDENCIAL")),
  area = num(col(a, "AREA_CONSTRUIDA")), pavimentos = num(col(a, "QTDE_PAVIMENTOS")),
  dt_aprov = dt(col(a, "DATA_APROVACAO")))

ids_ant <- col(b, "ID_PROJETO_EDIFICACOES")
inicio_ant <- setNames(dt(col(b, "DATA_COMUNICADO_INICIO_OBRA")), ids_ant)

obras <- obras |>
  mutate(
    estagio = case_when(
      !is.na(dt_baixa) & dt_baixa >= pmax(dt_inicio, dt_alvara, dt_aprov, na.rm = TRUE) ~ "Obra concluída (baixa)",
      !is.na(dt_inicio) ~ "Obra iniciada",
      !is.na(dt_alvara) ~ "Alvará emitido",
      !is.na(dt_aprov) ~ "Projeto aprovado",
      TRUE ~ "Situação desconhecida"),
    novidade = case_when(
      !(id %in% ids_ant) ~ "Novo no mês",
      !is.na(dt_inicio) & is.na(inicio_ant[id]) ~ "Começou a obra este mês",
      TRUE ~ ""),
    ref = pmax(dt_inicio, dt_alvara, dt_aprov, na.rm = TRUE),
    unidades = coalesce(und_res, 0) + coalesce(und_nres, 0)) |>
  # so o que interessa: licenciamento ativo, sem baixa, com movimento nos ultimos 24 meses
  filter(estagio %in% c("Obra iniciada", "Alvará emitido", "Projeto aprovado"),
         !grepl("regulariza", tolower(coalesce(tipo, ""))),
         !grepl("cancel|indefer|irregular", tolower(coalesce(sit_projeto, ""))),
         !is.na(ref), ref >= hoje - 730)

# Alvara vencido sem inicio de obra nao e oportunidade
obras <- obras |> filter(!(estagio == "Alvará emitido" & !is.na(dt_validade) & dt_validade < hoje))

# ---- Cruzamento obra x empresa pelo endereco (rua + numero) ----
suppressPackageStartupMessages(library(stringi))
TIPOS <- "^(RUA|R|AVENIDA|AVE|AV|ALAMEDA|AL|TRAVESSA|TV|TRV|PRACA|PCA|PC|RODOVIA|ROD|ESTRADA|EST|BECO|VIA|ANEL|VIELA)\\b\\.? *"
nrua <- function(x) {
  x <- toupper(stri_trans_general(x, "Latin-ASCII"))
  x <- gsub(TIPOS, "", trimws(x))
  x <- gsub("\\b(DE|DA|DO|DOS|DAS|E)\\b", " ", x)
  gsub(" +", " ", trimws(gsub("[^A-Z0-9 ]", " ", x)))
}
# PBH: "AVE DO CONTORNO, 7409, 7419,RUA MARQUES DE MARICA, 55" -> chaves rua|numero
chaves_pbh <- function(end) {
  if (is.na(end) || end == "") return(character())
  rua <- NA; out <- character()
  for (t in trimws(strsplit(end, ",")[[1]])) {
    if (grepl("^[0-9]+[A-Z]?$", t)) { if (!is.na(rua)) out <- c(out, paste0(rua, "|", sub("[A-Z]$", "", t))) }
    else if (t != "") rua <- nrua(t)
  }
  unique(out)
}
# Receita/CNO: "AVENIDA DO CONTORNO 7409 SALA 2" -> rua|numero
chave_receita <- function(end) {
  e <- toupper(stri_trans_general(coalesce(end, ""), "Latin-ASCII"))
  m <- regmatches(e, regexec("^(.*?)\\s+([0-9]+)\\b", e, perl = TRUE))
  vapply(m, function(v) if (length(v) == 3) paste0(nrua(v[2]), "|", v[3]) else NA_character_, "")
}

obras$chaves <- lapply(obras$endereco, chaves_pbh)
ch <- tibble(id = rep(obras$id, lengths(obras$chaves)), chave = unlist(obras$chaves))

vinc <- tibble(id = character(), resp = character(), cnpj = character(), contato = character(),
               fonte = character(), conf = numeric())
if (file.exists("data/obras_cno.csv")) {
  cno <- read_csv("data/obras_cno.csv", col_types = cols(.default = "c")) |>
    filter(Município == "Belo Horizonte", Responsável != "Pessoa física") |>
    mutate(chave = chave_receita(Endereço))
  vinc <- bind_rows(vinc, ch |> inner_join(cno, by = "chave", relationship = "many-to-many") |>
    transmute(id, resp = Responsável, cnpj = `CNPJ do responsável`, contato = `Contato do responsável`,
              fonte = paste("CNO da Receita:", Qualificação), conf = 1))
}
if (file.exists("data/empresas_planilha.csv")) {
  emp <- read_csv("data/empresas_planilha.csv", col_types = cols(.default = "c")) |>
    filter(Município == "Belo Horizonte",
           Segmento %in% c("Construtora / incorporadora", "Acabamento e reforma")) |>
    mutate(chave = chave_receita(Endereço))
  vinc <- bind_rows(vinc, ch |> inner_join(emp, by = "chave", relationship = "many-to-many") |>
    transmute(id, resp = coalesce(`Razão social`, `Nome fantasia`), cnpj = CNPJ,
              contato = gsub("^( / )+|( / )+$", "", gsub("( / )+", " / ", paste(coalesce(`Telefone 1`, ""), coalesce(`Telefone 2`, ""), coalesce(`E-mail`, ""), sep = " / "))),
              fonte = paste("Empresa registrada no endereço da obra:", Segmento),
              conf = ifelse(Segmento == "Construtora / incorporadora", 0.7, 0.4)))
}
vinc <- vinc |> arrange(id, desc(conf)) |> group_by(id) |>
  summarise(resp = paste(unique(resp), collapse = " | "), cnpj = paste(unique(cnpj), collapse = " | "),
            contato = paste(unique(contato[contato != ""]), collapse = " | "),
            fonte = first(fonte), conf = max(conf), .groups = "drop")
obras <- obras |> left_join(vinc, by = "id")
cat("Obras com responsavel identificado:", sum(!is.na(obras$resp)), "\n")

# ---- ICO das obras (pesos do prompt mestre: 30/25/15/20/10) ----
obras <- obras |>
  mutate(
    s_comp = case_when(grepl("RESID|MISTO", toupper(coalesce(uso, ""))) & unidades > 0 ~ 1,
                       grepl("NAO RESID|NÃO RESID", toupper(coalesce(uso, ""))) ~ 0.7, TRUE ~ 0.5),
    s_est = case_when(estagio == "Obra iniciada" ~ 1, estagio == "Alvará emitido" ~ 0.8, TRUE ~ 0.5),
    s_emp = coalesce(conf, 0),
    s_tam = pmin(1, log10(1 + unidades) / 2) * 0.6 + pmin(1, log10(1 + coalesce(area, 0)) / 4) * 0.4,
    s_nov = ifelse(novidade != "", 1, pmin(1, pmax(0, 1 - as.numeric(hoje - ref) / 730))),
    ico = round(30 * s_comp + 25 * s_est + 15 * s_emp + 20 * s_tam + 10 * s_nov, 1),
    confianca = case_when(coalesce(conf, 0) >= 1 | estagio == "Obra iniciada" ~ "Alta",
                          coalesce(conf, 0) > 0 | estagio == "Alvará emitido" ~ "Média",
                          TRUE ~ "Baixa"))

fmt <- function(d) ifelse(is.na(d), "", format(d, "%d/%m/%Y"))
out <- obras |>
  arrange(desc(novidade != ""), desc(ico)) |>
  transmute(
    ICO = ico, Confiança = confianca, Estágio = estagio, Novidade = novidade, Endereço = endereco,
    Uso = uso, `Unidades residenciais` = und_res, `Unidades não residenciais` = und_nres,
    `Área construída (m²)` = area, Pavimentos = pavimentos,
    `Responsável provável` = coalesce(resp, ""), `CNPJ do responsável` = coalesce(cnpj, ""),
    `Contato do responsável` = coalesce(contato, ""), `Fonte do vínculo` = coalesce(fonte, ""),
    `Início da obra` = fmt(dt_inicio), `Alvará` = alvara, `Emissão do alvará` = fmt(dt_alvara),
    `Validade do alvará` = fmt(dt_validade), `Aprovação` = fmt(dt_aprov),
    Título = titulo, Processo = processo, ID = id)

if (nrow(out) == 0) stop("Zero obras ativas na PBH: tratar como falha")
write_csv(out, "data/obras_pbh.csv", na = "")
cat("Obras ativas:", nrow(out), "\n"); print(count(out, Estágio)); print(count(out, Confiança))
write_csv(tibble(fonte = "PBH projetos licenciados", arquivo = atual$name, obras = nrow(out),
                 novas = sum(out$Novidade != ""), com_responsavel = sum(out$`Responsável provável` != ""),
                 gerado_em = format(Sys.time(), "%d/%m/%Y %H:%M")),
          "data/resumo_pbh.csv")
