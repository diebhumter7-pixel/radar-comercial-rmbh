# Aba 2: empresas ativas da RMBH com marmoraria (CNAE 2391) so como atividade secundaria. Rodar so manualmente.
suppressPackageStartupMessages({ library(readr); library(dplyr); library(stringi) })
TOKEN <- Sys.getenv("RFB_TOKEN", "YggdBLfdninEJX9")
WEBDAV <- "https://arquivos.receitafederal.gov.br/public.php/webdav"
DAV <- paste0("https://arquivos.receitafederal.gov.br/public.php/dav/files/", TOKEN)
TMP <- "tmp"; dir.create(TMP, showWarnings = FALSE); dir.create("out", showWarnings = FALSE)
RMBH <- c("Baldim","Belo Horizonte","Betim","Brumadinho","Caeté","Capim Branco","Confins","Contagem","Esmeraldas","Florestal","Ibirité","Igarapé","Itaguara","Itatiaiuçu","Jaboticatubas","Juatuba","Lagoa Santa","Mário Campos","Mateus Leme","Matozinhos","Nova Lima","Nova União","Pedro Leopoldo","Raposos","Ribeirão das Neves","Rio Acima","Rio Manso","Sabará","Santa Luzia","São Joaquim de Bicas","São José da Lapa","Sarzedo","Taquaraçu de Minas","Vespasiano")
norm <- function(x) toupper(stri_trans_general(x, "Latin-ASCII"))
sh <- function(cmd) { cat(">", cmd, "\n"); if (system(cmd) != 0) stop("falhou: ", cmd) }
lst <- system2("curl", c("-s", "-X", "PROPFIND", "-H", shQuote("Depth: 1"), "-u", paste0(TOKEN, ":"), WEBDAV), stdout = TRUE)
meses <- sort(unique(unlist(regmatches(lst, gregexpr("20[0-9]{2}-[0-9]{2}", lst)))))
if (!length(meses)) stop("Nao consegui listar os meses da Receita")
MES <- tail(meses, 1); cat("Base da Receita:", MES, "\n")
baixar <- function(arq) {
  dest <- file.path(TMP, arq)
  sh(sprintf("curl -sSfL --retry 8 --retry-delay 30 -u %s: -o %s %s/%s/%s", TOKEN, dest, DAV, MES, arq))
  if (system(sprintf("unzip -tqq %s", dest)) != 0) stop("Arquivo corrompido ou incompleto: ", arq)
  dest
}
z <- baixar("Municipios.zip")
mun <- read_delim(pipe(sprintf("unzip -p %s | iconv -f CP1252 -t utf-8", z)), delim = ";", col_names = c("cod", "nome"), col_types = "cc", quote = '"')
unlink(z)
alvo <- norm(RMBH); mun <- mun |> filter(norm(nome) %in% alvo); mapa_nome <- setNames(RMBH, alvo)
est <- list()
for (i in 0:9) {
  z <- baixar(sprintf("Estabelecimentos%d.zip", i)); mg <- file.path(TMP, "mg.csv")
  sh(sprintf("unzip -p %s | iconv -f CP1252 -t utf-8 -c | grep -F ';\"MG\";' > %s || true", z, mg)); unlink(z)
  d <- read_delim(mg, delim = ";", col_names = FALSE, col_types = cols(.default = "c"), quote = '"', progress = FALSE)
  unlink(mg)
  d <- d |> filter(X20 == "MG", X21 %in% mun$cod, X6 == "02", grepl("(^|,)2391", X13), !(substr(X12, 1, 4) %in% c("2391", "0810")))
  cat("Arquivo", i, "->", nrow(d), "estabelecimentos\n")
  est[[i + 1]] <- d
}
est <- bind_rows(est)
if (nrow(est) == 0) stop("Zero estabelecimentos encontrados: tratar como falha")
writeLines(paste0('"', unique(est$X1), '"'), file.path(TMP, "ids.txt"))
emp_arq <- file.path(TMP, "emp.csv"); file.create(emp_arq)
for (i in 0:9) {
  z <- baixar(sprintf("Empresas%d.zip", i))
  sh(sprintf("unzip -p %s | iconv -f CP1252 -t utf-8 -c | awk -F';' 'NR==FNR{a[$1];next} ($1 in a)' %s - >> %s", z, file.path(TMP, "ids.txt"), emp_arq)); unlink(z)
}
emp <- read_delim(emp_arq, delim = ";", col_names = FALSE, col_types = cols(.default = "c"), quote = '"')
fone <- function(ddd, n) ifelse(is.na(n) | n == "", "", paste0("(", ddd, ") ", n))
limpa <- function(x) { x <- trimws(x); x <- sub(" [0-9]{11}$", "", x); x <- sub("^[0-9]{2}[.][0-9]{3}[.][0-9]{3} ", "", x); trimws(x) }
out <- est |>
  left_join(emp |> select(X1, razao = X2) |> distinct(X1, .keep_all = TRUE), by = "X1") |>
  mutate(cnpj = paste0(X1, X2, X3), nome = limpa(ifelse(!is.na(X5) & X5 != "", X5, razao)),
         municipio = unname(mapa_nome[norm(mun$nome[match(X21, mun$cod)])])) |>
  filter(!is.na(nome), nome != "") |> distinct(cnpj, .keep_all = TRUE) |> arrange(municipio, nome) |>
  transmute("Marmoraria" = nome, "Telefone 1" = fone(X22, X23), "Município" = municipio, "Bairro" = X18, "Telefone 2" = fone(X24, X25))
write_csv(out, "out/aba2.csv", na = "")
cat("Total:", nrow(out), "\n")
