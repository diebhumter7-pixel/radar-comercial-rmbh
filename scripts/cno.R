# Radar Comercial RMBH - Cadastro Nacional de Obras (CNO, Receita Federal)
# Obras ativas nos 34 municipios da RMBH com o responsavel (construtora/incorporadora).
# Fonte: dados.gov.br "Cadastro Nacional de Obras - CNO" (compartilhamento oficial da Receita).
# Se o arquivo oficial estiver corrompido, registra a limitacao e segue (nao derruba o fluxo).

suppressPackageStartupMessages({ library(readr); library(dplyr); library(stringi) })
dir.create("tmp", showWarnings = FALSE); dir.create("data", showWarnings = FALSE)

TOKEN <- "PC6732BXG9B98W3"  # compartilhamento oficial do CNO (link do dados.gov.br)
RMBH <- c("Baldim","Belo Horizonte","Betim","Brumadinho","Caeté","Capim Branco","Confins",
  "Contagem","Esmeraldas","Florestal","Ibirité","Igarapé","Itaguara","Itatiaiuçu",
  "Jaboticatubas","Juatuba","Lagoa Santa","Mário Campos","Mateus Leme","Matozinhos",
  "Nova Lima","Nova União","Pedro Leopoldo","Raposos","Ribeirão das Neves","Rio Acima",
  "Rio Manso","Sabará","Santa Luzia","São Joaquim de Bicas","São José da Lapa","Sarzedo",
  "Taquaraçu de Minas","Vespasiano")
norm <- function(x) toupper(trimws(stri_trans_general(x, "Latin-ASCII")))
mapa <- setNames(RMBH, norm(RMBH))

status <- function(msg, n = 0) {
  write_csv(tibble(fonte = "CNO Receita Federal", situacao = msg, obras = n,
                   verificado_em = format(Sys.time(), "%d/%m/%Y %H:%M")), "data/resumo_cno.csv")
  cat("CNO:", msg, "\n")
}

z <- "tmp/cno.zip"
# lista o compartilhamento pelo WebDAV oficial (mesmo canal usado para o CNPJ) e baixa o zip
lst <- system2("curl", c("-s", "-X", "PROPFIND", "-H", shQuote("Depth: 1"), "-u", paste0(TOKEN, ":"),
  "https://arquivos.receitafederal.gov.br/public.php/webdav/"), stdout = TRUE)
zips <- unique(unlist(regmatches(lst, gregexpr("[^/<>]+\\.zip", lst, ignore.case = TRUE))))
cat("Arquivos no compartilhamento:", zips, "\n")
alvo_zip <- if (length(zips)) zips[1] else ""
url <- if (alvo_zip != "") sprintf("https://arquivos.receitafederal.gov.br/public.php/dav/files/%s/%s", TOKEN, alvo_zip) else
  "https://arquivos.receitafederal.gov.br/public.php/webdav/"
ok <- system(sprintf("curl -sSfL --retry 5 --retry-delay 30 -u %s: -o %s '%s'", TOKEN, z, url)) == 0
if (!ok) { status("indisponivel: download falhou"); quit(save = "no", status = 0) }
cat("Tamanho baixado:", file.size(z), "bytes\n")
if (system(sprintf("unzip -tqq %s", z)) != 0) {
  status(sprintf("indisponivel: cno.zip da Receita corrompido/truncado (%s bytes)", file.size(z)))
  quit(save = "no", status = 0)
}
arqs <- system(sprintf("unzip -Z1 %s", z), intern = TRUE); print(arqs)
alvo <- arqs[grepl("^cno\\.csv$", basename(tolower(arqs)))][1]
if (is.na(alvo)) { status("indisponivel: CNO.CSV nao encontrado no zip"); quit(save = "no", status = 0) }

sh <- sprintf("unzip -p %s '%s' | iconv -f CP1252 -t utf-8 -c", z, alvo)
l1 <- readLines(pipe(paste(sh, "| head -2")), warn = FALSE); print(l1)
delim <- if (grepl(";", l1[1])) ";" else ","
tem_cab <- grepl("[A-Za-z]", strsplit(l1[1], delim, fixed = TRUE)[[1]][1])
NOMES <- c("cno","cod_pais","pais","dt_inicio","dt_inicio_resp","dt_registro","cno_vinculado","cep",
  "ni_resp","qualif","nome","cod_mun","municipio","tipo_logr","logradouro","numero","bairro","uf",
  "caixa_postal","complemento","unidade","area","situacao","dt_situacao","nome_empresarial")
d <- read_delim(pipe(sh), delim = delim, col_names = NOMES, skip = as.integer(tem_cab),
                col_types = cols(.default = "c"), quote = '"', progress = FALSE)
cat("Linhas lidas no CNO:", nrow(d), "\n")
if (nrow(d) == 0) { status("falha: CNO lido com zero linhas"); quit(save = "no", status = 0) }

QUALIF <- c("0070" = "Proprietário do imóvel", "0057" = "Dono da obra", "0064" = "Incorporador",
  "0053" = "Construtora", "0111" = "Líder de consórcio", "0109" = "Consórcio",
  "0110" = "Construção em nome coletivo")
hoje <- Sys.Date()
o <- d |>
  mutate(uf_n = norm(uf), mun_n = norm(municipio), dt_ini = as.Date(dt_inicio)) |>
  filter(uf_n %in% c("MG", "MINAS GERAIS"), mun_n %in% names(mapa),
         as.integer(situacao) == 2, !is.na(dt_ini), dt_ini >= hoje - 730) |>
  mutate(ni_resp = gsub("\\D", "", ni_resp),
         qualif = unname(QUALIF[sprintf("%04d", as.integer(qualif))]),
         Município = unname(mapa[mun_n]))

emp <- tryCatch(read_csv("data/empresas_planilha.csv", col_types = cols(.default = "c")),
                error = function(e) NULL)
contato <- if (is.null(emp)) tibble(CNPJ = character(), contato = character()) else
  emp |> transmute(CNPJ, contato = gsub("^( / )+|( / )+$", "", gsub("( / )+", " / ",
    paste(coalesce(`Telefone 1`, ""), coalesce(`Telefone 2`, ""), coalesce(`E-mail`, ""), sep = " / "))))

out <- o |>
  left_join(contato, by = c("ni_resp" = "CNPJ")) |>
  arrange(desc(dt_ini)) |>
  transmute(
    `Início da obra` = format(dt_ini, "%d/%m/%Y"), Município, Bairro = bairro,
    Endereço = trimws(paste(tipo_logr, logradouro, numero, coalesce(complemento, ""))),
    CEP = cep, `Área` = paste(area, coalesce(unidade, "")), `Nome da obra` = ifelse(ni_resp == "" | is.na(ni_resp), "", nome),  # PF: sem nome (dado pessoal)
    Responsável = ifelse(ni_resp == "" | is.na(ni_resp), "Pessoa física", nome_empresarial),
    `CNPJ do responsável` = ni_resp, Qualificação = qualif,
    `Contato do responsável` = coalesce(contato, ""), CNO = cno)

if (nrow(out) == 0) { status("falha: zero obras ativas da RMBH no CNO"); quit(save = "no", status = 0) }
write_csv(out, "data/obras_cno.csv", na = "")
status("ok", nrow(out))
print(count(out, Município, sort = TRUE), n = 40)
