# =============================================================================
# Ceasa/RS - baixa os boletins diários de preços (PDF no Google Drive público)
# e grava "Base Ceasa/ceasa_AAAA-MM-DD.txt" (uma linha por produto:
# "Produto UND R$ max R$ mais_frequente R$ min"), lido pelo resumo_coletas.R.
#
# Guarda UM boletim por semana: o primeiro publicado na semana (normalmente o
# de segunda-feira), para todas as semanas posteriores ao último arquivo salvo.
#
# Feito para rodar no GitHub Actions. Na rede da empresa o download do Google
# Drive é bloqueado: lá os boletins são lidos pelo Claude (comando /coleta-semanal).
# =============================================================================

suppressPackageStartupMessages({ library(httr); library(pdftools) })

PASTA      <- Sys.getenv("PASTA_COLETAS", "Z:/ASSEC/Modelos de Previsão/1_INPC/1_PROJEÇÕES/2_Análises/2_Alta frequência/Coletas/Coleta automática")
PASTA_BASE <- file.path(PASTA, "Base Ceasa")
dir.create(PASTA_BASE, showWarnings = FALSE, recursive = TRUE)
UA <- add_headers(`User-Agent` = "Mozilla/5.0 (Windows NT 10.0; Win64; x64)")
pega <- function(url) {
  r <- GET(url, UA, config(ssl_options = 2), timeout(90))
  stop_for_status(r); content(r, as = "text", encoding = "UTF-8")
}

# ---- 1. Pastas do Drive do mês atual e do anterior --------------------------
MESES <- c("JANEIRO", "FEVEREIRO", "MARÇO", "ABRIL", "MAIO", "JUNHO", "JULHO",
           "AGOSTO", "SETEMBRO", "OUTUBRO", "NOVEMBRO", "DEZEMBRO")
pag <- pega("https://ceasa.rs.gov.br/cotacoes-de-precos")
m <- regmatches(pag, gregexpr('<a[^>]+href="(https://drive\\.google\\.com[^"]+)"[^>]*>(.*?)</a>', pag, perl = TRUE))[[1]]
href  <- sub('.*href="([^"]+)".*', "\\1", m)
texto <- toupper(trimws(gsub("<[^>]+>|&[a-z]+;", "", sub('.*?>(.*)</a>$', "\\1", m, perl = TRUE))))
texto <- gsub("MAR.O", "MARÇO", texto)
pasta_id <- function(h) sub(".*/folders/([A-Za-z0-9_-]+).*", "\\1", h)

hoje <- Sys.Date(); mes <- as.integer(format(hoje, "%m"))
i0 <- which(texto == MESES[mes])[1]               # 1º bloco da página = ano mais recente
if (is.na(i0)) stop("Não achei a pasta de ", MESES[mes], " na página do Ceasa/RS")
mes_ant <- if (mes == 1) 12 else mes - 1
ia <- if (mes > 1) {
  tail(which(texto == MESES[mes_ant] & seq_along(texto) < i0), 1)
} else {
  which(texto == "DEZEMBRO" & seq_along(texto) > i0)[1]
}
pastas <- unique(pasta_id(href[c(ia, i0)]))

# ---- 2. Lista os PDFs (visão embutida da pasta pública) ----------------------
lista <- do.call(rbind, lapply(pastas, function(id) {
  h <- pega(paste0("https://drive.google.com/embeddedfolderview?id=", id))
  e <- regmatches(h, gregexpr('id="entry-([A-Za-z0-9_-]+)".*?flip-entry-title">([^<]+)<', h, perl = TRUE))[[1]]
  if (!length(e)) return(NULL)
  data.frame(id = sub('id="entry-([A-Za-z0-9_-]+)".*', "\\1", e, perl = TRUE),
             titulo = sub('.*flip-entry-title">([^<]+)<', "\\1", e, perl = TRUE), stringsAsFactors = FALSE)
}))
if (is.null(lista) || !nrow(lista)) stop("Nenhum boletim listado nas pastas do Drive: ", paste(pastas, collapse = ", "))
lista$data <- as.Date(regmatches(lista$titulo, regexpr("\\d{2}/\\d{2}/\\d{4}", lista$titulo)), "%d/%m/%Y")
lista <- lista[!is.na(lista$data) & lista$data <= hoje, ]

# ---- 3. Escolhe o 1º boletim de cada semana ainda não salva -----------------
salvos <- as.Date(sub("ceasa_(.*)\\.txt", "\\1", list.files(PASTA_BASE, pattern = "^ceasa_\\d{4}-\\d{2}-\\d{2}\\.txt$")))
semana <- function(d) format(d, "%G-%V")
ult <- if (length(salvos)) max(salvos) else as.Date("1900-01-01")
cand <- lista[lista$data > ult & !semana(lista$data) %in% semana(salvos), ]
cand <- cand[order(cand$data), ]
cand <- cand[!duplicated(semana(cand$data)), ]
if (!nrow(cand)) { cat("Ceasa: nenhum boletim novo.\n"); quit(save = "no") }

# ---- 4. Baixa e converte -----------------------------------------------------
re <- "^(.+?) (KG|DZ|UND|MOL|BDJ|CXT|CX|VASO)\\b(.*?) R\\$ ?([0-9.,]+) R\\$ ?([0-9.,]+) R\\$ ?([0-9.,]+)$"
for (i in seq_len(nrow(cand))) {
  tmp <- tempfile(fileext = ".pdf")
  r <- GET(paste0("https://drive.usercontent.google.com/download?id=", cand$id[i], "&export=download"),
           UA, config(ssl_options = 2), write_disk(tmp, overwrite = TRUE), timeout(120))
  stop_for_status(r)
  l <- unlist(strsplit(pdf_text(tmp), "\n"))
  l <- gsub("\\s+", " ", trimws(l))
  l <- l[grepl(re, l, perl = TRUE)]
  l <- gsub("(\\d),(\\d{3})", "\\1\\2", l)                       # separador de milhar, se houver
  if (length(l) < 50) stop("Boletim ", format(cand$data[i], "%d/%m/%Y"), ": só ", length(l),
                           " linhas reconhecidas - o layout do PDF pode ter mudado")
  arq <- file.path(PASTA_BASE, paste0("ceasa_", format(cand$data[i]), ".txt"))
  writeLines(c(paste("DATA", format(cand$data[i], "%d/%m/%Y")), l), arq, useBytes = TRUE)
  cat("Ceasa: salvo", basename(arq), "-", length(l), "produtos\n")
}
