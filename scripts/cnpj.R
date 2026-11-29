# Radar Comercial RMBH - Fase CNPJ
# Baixa a base aberta de CNPJ da Receita Federal, um arquivo de cada vez,
# e guarda so as empresas ativas da RMBH nos ramos que interessam a marmoraria.
# Roda no GitHub Actions (agendado 1x por mes). Saida: data/empresas_planilha.csv

suppressPackageStartupMessages({ library(readr); library(dplyr); library(stringi) })

TOKEN <- Sys.getenv("RFB_TOKEN", "YggdBLfdninEJX9")
WEBDAV <- "https://arquivos.receitafederal.gov.br/public.php/webdav"
DAV <- paste0("https://arquivos.receitafederal.gov.br/public.php/dav/files/", TOKEN)
TMP <- "tmp"; dir.create(TMP, showWarnings = FALSE); dir.create("data", showWarnings = FALSE)

RMBH <- c("Baldim","Belo Horizonte","Betim","Brumadinho","Caeté","Capim Branco","Confins",
  "Contagem","Esmeraldas","Florestal","Ibirité","Igarapé","Itaguara","Itatiaiuçu",
  "Jaboticatubas","Juatuba","Lagoa Santa","Mário Campos","Mateus Leme","Matozinhos",
  "Nova Lima","Nova União","Pedro Leopoldo","Raposos","Ribeirão das Neves","Rio Acima",
  "Rio Manso","Sabará","Santa Luzia","São Joaquim de Bicas","São José da Lapa","Sarzedo",
  "Taquaraçu de Minas","Vespasiano")
PERTO <- c("Vespasiano","São José da Lapa","Lagoa Santa","Confins","Pedro Leopoldo",
  "Santa Luzia","Matozinhos","Ribeirão das Neves","Belo Horizonte","Jaboticatubas","Capim Branco")

# Segmentos por prefixo do CNAE principal (subclasse com 7 digitos)
SEG <- list(
  "Marmoraria / pedras"       = c("2391", "0810"),
  "Construtora / incorporadora" = c("4110", "4120", "4211", "4213", "4292", "4299"),
  "Acabamento e reforma"      = c("4330", "4399", "4321", "4322"),
  "Material de construção"    = c("4744", "4679", "4742"),
  "Arquitetura / engenharia"  = c("7111", "7112", "7119"),
  "Funerária / cemitério"     = c("9603"))
segmento <- function(cnae) {
  out <- rep(NA_character_, length(cnae))
  for (s in names(SEG)) out[is.na(out) & substr(cnae, 1, 4) %in% SEG[[s]]] <- s
  out
}
norm <- function(x) toupper(stri_trans_general(x, "Latin-ASCII"))
sh <- function(cmd) { cat(">", cmd, "\n"); if (system(cmd) != 0) stop("falhou: ", cmd) }

# 1. mes mais recente publicado
lst <- system2("curl", c("-s", "-X", "PROPFIND", "-H", shQuote("Depth: 1"),
                         "-u", paste0(TOKEN, ":"), WEBDAV), stdout = TRUE)
meses <- sort(unique(unlist(regmatches(lst, gregexpr("20[0-9]{2}-[0-9]{2}", lst)))))
if (!length(meses)) stop("Nao consegui listar os meses da Receita (token ou endereco mudou?)")
MES <- tail(meses, 1); cat("Base da Receita:", MES, "\n")

baixar <- function(arq) {
  dest <- file.path(TMP, arq)
  sh(sprintf("curl -sSfL --retry 8 --retry-delay 30 -u %s: -o %s %s/%s/%s",
             TOKEN, dest, DAV, MES, arq))
  # confere se o zip veio inteiro (download cortado e a perda de linha mais silenciosa)
  if (system(sprintf("unzip -tqq %s", dest)) != 0) stop("Arquivo corrompido ou incompleto: ", arq)
  dest
}

# 2. codigos de municipio da Receita (tabela propria, nao e o IBGE)
z <- baixar("Municipios.zip")
mun <- read_delim(pipe(sprintf("unzip -p %s | iconv -f CP1252 -t utf-8", z)), delim = ";",
                  col_names = c("cod", "nome"), col_types = "cc", quote = '"')
unlink(z)
alvo <- norm(RMBH)
mun <- mun |> filter(norm(nome) %in% alvo)
mapa_nome <- setNames(RMBH, alvo)

# 3. estabelecimentos: um arquivo por vez, filtra MG -> RMBH, ativos, ramos
est <- list()
for (i in 0:9) {
  z <- baixar(sprintf("Estabelecimentos%d.zip", i))
  mg <- file.path(TMP, "mg.csv")
  sh(sprintf("unzip -p %s | iconv -f CP1252 -t utf-8 -c | grep -F ';\"MG\";' > %s || true", z, mg))
  unlink(z)
  d <- read_delim(mg, delim = ";", col_names = FALSE, col_types = cols(.default = "c"),
                  quote = '"', progress = FALSE)
  unlink(mg)
  d <- d |> filter(X20 == "MG", X21 %in% mun$cod, X6 == "02") |>
    mutate(segmento = segmento(X12),
           marm_sec = grepl("2391", X13)) |>
    mutate(segmento = ifelse(is.na(segmento) & marm_sec, "Marmoraria / pedras", segmento)) |>
    filter(!is.na(segmento))
  cat("Arquivo", i, "->", nrow(d), "estabelecimentos\n")
  est[[i + 1]] <- d
}
est <- bind_rows(est)
if (nrow(est) == 0) stop("Zero estabelecimentos encontrados: tratar como falha")
ids <- unique(est$X1)
writeLines(paste0('"', ids, '"'), file.path(TMP, "ids.txt"))

# 4. empresas (razao social, porte, capital) e simples/MEI so dos CNPJs achados
filtra_ids <- function(arq, saida) {
  z <- baixar(arq)
  sh(sprintf("unzip -p %s | iconv -f CP1252 -t utf-8 -c | awk -F';' 'NR==FNR{a[$1];next} ($1 in a)' %s - >> %s",
             z, file.path(TMP, "ids.txt"), saida))
  unlink(z)
}
emp_arq <- file.path(TMP, "emp.csv"); sim_arq <- file.path(TMP, "sim.csv")
file.create(emp_arq, sim_arq)
for (i in 0:9) filtra_ids(sprintf("Empresas%d.zip", i), emp_arq)
filtra_ids("Simples.zip", sim_arq)
emp <- read_delim(emp_arq, delim = ";", col_names = FALSE, col_types = cols(.default = "c"), quote = '"')
sim <- read_delim(sim_arq, delim = ";", col_names = FALSE, col_types = cols(.default = "c"), quote = '"')

PORTE <- c("00" = "Não informado", "01" = "Microempresa", "03" = "Pequeno porte", "05" = "Demais")
fone <- function(ddd, n) ifelse(is.na(n) | n == "", "", paste0("(", ddd, ") ", n))
data_br <- function(x) ifelse(is.na(x) | nchar(x) != 8, "", paste0(substr(x,7,8), "/", substr(x,5,6), "/", substr(x,1,4)))
hoje <- Sys.Date()

out <- est |>
  left_join(emp |> select(X1, razao = X2, capital = X5, porte = X6), by = "X1") |>
  left_join(sim |> select(X1, mei = X5), by = "X1") |>
  mutate(
    CNPJ = paste0(X1, X2, X3),
    municipio = unname(mapa_nome[norm(mun$nome[match(X21, mun$cod)])]),
    abertura = as.Date(X11, "%Y%m%d"),
    nova = !is.na(abertura) & abertura >= hoje - 365,
    MEI = ifelse(!is.na(mei) & mei == "S", "Sim", "Não"),
    perto = municipio %in% PERTO) |>
  transmute(
    Segmento = segmento, `Razão social` = razao, `Nome fantasia` = X5, CNPJ,
    Município = municipio, Bairro = X18,
    Endereço = trimws(paste(X14, X15, X16, ifelse(is.na(X17), "", X17))),
    CEP = X19, `Telefone 1` = fone(X22, X23), `Telefone 2` = fone(X24, X25),
    `E-mail` = tolower(ifelse(is.na(X28), "", X28)),
    Abertura = data_br(X11), `Aberta há < 1 ano` = ifelse(nova, "Sim", ""),
    Porte = unname(PORTE[porte]), MEI, `Capital social` = capital,
    `CNAE principal` = X12, `Matriz/Filial` = ifelse(X4 == "1", "Matriz", "Filial"),
    .perto = perto, .nova = nova)

# Na planilha: sem MEI (pedreiros e autonomos), exceto marmorarias e funerarias
plan <- out |>
  filter(MEI == "Não" | Segmento %in% c("Marmoraria / pedras", "Funerária / cemitério")) |>
  arrange(match(Segmento, names(SEG)), desc(.nova), desc(.perto), Município) |>
  select(-.perto, -.nova)

if (nrow(plan) == 0) stop("Zero empresas para a planilha: tratar como falha")
write_csv(plan, "data/empresas_planilha.csv", na = "")
resumo <- plan |> count(Segmento, name = "empresas")
write_csv(resumo |> mutate(base_receita = MES, gerado_em = format(Sys.time(), "%d/%m/%Y %H:%M")),
          "data/resumo.csv")
print(resumo)
cat("Total na planilha:", nrow(plan), "| total RMBH com MEI:", nrow(out), "\n")
