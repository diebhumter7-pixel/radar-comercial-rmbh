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

dt <- function(x) as.Date(parse_date_time(x, orders = c("dmy HMS", "dmy", "ymd HMS", "ymd"), quiet = TRUE))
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
  dt_aprov = dt(col(a, "DATA_APROVACAO")), link = col(a, "LINK_SIATU_EDIFICACAO"))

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

# Potencial: quantas pecas de marmoraria a obra tende a usar (unidades e area), 0-100
obras <- obras |>
  mutate(
    s_tam = pmin(1, log10(1 + unidades) / 2) * 0.6 + pmin(1, log10(1 + coalesce(area, 0)) / 4) * 0.4,
    s_est = case_when(estagio == "Obra iniciada" ~ 1, estagio == "Alvará emitido" ~ 0.8, TRUE ~ 0.5),
    s_nov = ifelse(novidade != "", 1, pmax(0, 1 - as.numeric(hoje - ref) / 730)),
    potencial = round(100 * (0.45 * s_tam + 0.35 * s_est + 0.20 * s_nov), 1))

fmt <- function(d) ifelse(is.na(d), "", format(d, "%d/%m/%Y"))
out <- obras |>
  arrange(desc(novidade != ""), desc(potencial)) |>
  transmute(
    Potencial = potencial, Estágio = estagio, Novidade = novidade, Endereço = endereco,
    Uso = uso, `Unidades residenciais` = und_res, `Unidades não residenciais` = und_nres,
    `Área construída (m²)` = area, Pavimentos = pavimentos,
    `Início da obra` = fmt(dt_inicio), `Alvará` = alvara, `Emissão do alvará` = fmt(dt_alvara),
    `Validade do alvará` = fmt(dt_validade), `Aprovação` = fmt(dt_aprov),
    Título = titulo, Processo = processo, `Link SIATU` = link, ID = id)

if (nrow(out) == 0) stop("Zero obras ativas na PBH: tratar como falha")
write_csv(out, "data/obras_pbh.csv", na = "")
cat("Obras ativas:", nrow(out), "\n"); print(count(out, Estágio)); print(count(out, Novidade))
write_csv(tibble(fonte = "PBH projetos licenciados", arquivo = atual$name, obras = nrow(out),
                 novas = sum(out$Novidade != ""), gerado_em = format(Sys.time(), "%d/%m/%Y %H:%M")),
          "data/resumo_pbh.csv")
