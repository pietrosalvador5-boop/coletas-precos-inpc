# =============================================================================
# Resumo das coletas semanais - alimentação no domicílio + combustíveis
# Gera "Coletas Alimentos no domicilio - automática.xlsx" no formato da
# planilha "Coletas Alimentos no domicilio": uma aba por fonte, itens nas
# linhas, semanas nas colunas, e a aba "Resumo Alimentação no Domicílio".
#
# Fontes (rodar antes os scripts de coleta):
#   Zaffari        -> Base Zaffari/ZAF_<data>.csv          (coleta_zaffari.R)
#   Pão de Açúcar  -> Base Pão de Açúcar/PA_<data>.csv     (coleta_pao_de_acucar.R)
#   Ceasa          -> Base Ceasa/ceasa_<data>.txt          (boletins Ceasa/RS)
#   ANP            -> baixado aqui (resumo semanal do Levantamento de Preços)
#
# Preço por subitem nos mercados e no Ceasa = preço de referência ENCADEADO:
#   1ª semana: mediana do preço por kg/L dos produtos do subitem
#              (ou do preço da embalagem, quando não há kg/L, ex.: ovos);
#   semanas seguintes: preço anterior x (1 + variação do MESMO produto,
#              média geométrica entre os produtos pareados).
# Assim a razão entre duas colunas é a variação de preço de produtos iguais,
# sem efeito de troca de produtos na prateleira.
# "var. %" = última semana contra a anterior.
# =============================================================================

suppressPackageStartupMessages({ library(httr); library(readxl); library(dplyr); library(openxlsx) })

PASTA    <- Sys.getenv("PASTA_COLETAS", "Z:/ASSEC/Modelos de Previsão/1_INPC/1_PROJEÇÕES/2_Análises/2_Alta frequência/Coletas/Coleta automática")
ARQ_XLSX <- file.path(PASTA, Sys.getenv("ARQ_XLSX_COLETAS", "Coletas Alimentos no domicilio - automática.xlsx"))
SUBITENS <- read.csv2(file.path(PASTA, "termos_busca.csv"), fileEncoding = "UTF-8",
                      stringsAsFactors = FALSE)$subitem

# ---- Funções gerais ---------------------------------------------------------
jevons <- function(p1, p0) { r <- p1 / p0; r <- r[is.finite(r) & r > 0.5 & r < 2]
  if (!length(r)) NA_real_ else 100 * (exp(mean(log(r))) - 1) }

# Nível da 1ª semana nos mercados, com UMA unidade por subitem:
#   - kg ou L, se pelo menos metade dos produtos tem peso/volume no nome (ou é vendida por kg);
#   - ovos: preço por dúzia (bandejas de 6, 10, 12, 20, 30 unidades);
#   - demais: preço por unidade/embalagem (ex.: alface "unidade", abacaxi).
nivel_mercado <- function(a, s) {
  n <- tolower(iconv(a$nome, "UTF-8", "ASCII//TRANSLIT"))
  if (grepl("^1110044", s)) {
    q <- suppressWarnings(as.numeric(sub(".*?(\\d+)\\s*(unidades|un)\\b.*", "\\1", n, perl = TRUE)))
    q[!grepl("\\d+\\s*(unidades|un)\\b", n, perl = TRUE)] <- NA
    if (any(!is.na(q))) return(list(valor = median(a$preco[!is.na(q)] / (q[!is.na(q)] / 12)), unid = "R$/dúzia"))
  }
  if (mean(!is.na(a$kg)) >= 0.5) {
    k <- !is.na(a$kg)
    litro <- mean(grepl("\\d\\s*(ml|l|lt|litros?)\\b", n[k], perl = TRUE)) >= 0.5
    return(list(valor = median(a$kg[k]), unid = if (litro) "R$/L" else "R$/kg"))
  }
  list(valor = median(a$preco[is.na(a$kg)]), unid = "R$/unid.")
}

# itens: data.frame(data, subitem, id, preco, ...) - um registro por produto e data
# preco = preço comparado entre semanas (mesmo produto); nivel_fun = nível da 1ª semana
encadeia <- function(itens, ordem, nivel_fun) {
  datas <- sort(unique(itens$data))
  m <- matrix(NA_real_, length(ordem), length(datas), dimnames = list(ordem, format(datas)))
  unid <- setNames(rep(NA_character_, length(ordem)), ordem)
  for (s in ordem) {
    x <- itens[itens$subitem == s, ]
    nivel <- NA_real_; ant <- NULL
    for (j in seq_along(datas)) {
      a <- x[x$data == datas[j], ]
      if (!nrow(a)) next                                   # sem produto nesta semana
      if (is.na(nivel)) {
        nv <- nivel_fun(a, s); nivel <- nv$valor; unid[s] <- nv$unid
      } else if (!is.null(ant)) {
        pr <- inner_join(a[, c("id", "preco")], ant[, c("id", "preco")], by = "id")
        v <- jevons(pr$preco.x, pr$preco.y)
        if (!is.na(v)) nivel <- nivel * (1 + v / 100)      # sem pares: mantém o nível
      }
      m[s, j] <- nivel; ant <- a
    }
  }
  attr(m, "unid") <- unid
  m
}

le_mercado <- function(pasta, prefixo) {
  arqs <- list.files(file.path(PASTA, pasta), pattern = paste0("^", prefixo, "_\\d{4}-\\d{2}-\\d{2}\\.csv$"), full.names = TRUE)
  bind_rows(lapply(arqs, function(a) {
    read.csv2(a, fileEncoding = "UTF-8", stringsAsFactors = FALSE,
              colClasses = c(id = "character", sku = "character")) |>
      filter(estoque %in% c(TRUE, "TRUE"), !is.na(preco), preco > 0) |>
      transmute(data = as.Date(data), subitem, id, nome, preco, kg = preco_por_kg_l)
  }))
}

# ---- Zaffari e Pão de Açúcar ------------------------------------------------
zaf <- encadeia(le_mercado("Base Zaffari", "ZAF"), SUBITENS, nivel_mercado)
pa  <- encadeia(le_mercado("Base Pão de Açúcar", "PA"), SUBITENS, nivel_mercado)

# ---- Ceasa ------------------------------------------------------------------
re <- "^(.+?) (KG|DZ|UND|MOL|BDJ|CXT|CX|VASO)\\b(.*?) R\\$ ([0-9.]+) R\\$ ([0-9.]+) R\\$ ([0-9.]+)\\s*$"
arqs <- list.files(file.path(PASTA, "Base Ceasa"), pattern = "^ceasa_\\d{4}-\\d{2}-\\d{2}\\.txt$", full.names = TRUE)
ceasa_raw <- bind_rows(lapply(arqs, function(a) {
  l <- trimws(readLines(a, encoding = "UTF-8", warn = FALSE)); l <- l[grepl(re, l, perl = TRUE)]
  data.frame(data = as.Date(sub(".*ceasa_(.*)\\.txt$", "\\1", a)),
             id = trimws(sub(re, "\\1", l, perl = TRUE)),
             und = sub(re, "\\2", l, perl = TRUE),
             preco = as.numeric(sub(re, "\\5", l, perl = TRUE)), stringsAsFactors = FALSE)
}))
mapa <- read.csv2(file.path(PASTA, "mapa_ceasa.csv"), fileEncoding = "UTF-8", stringsAsFactors = FALSE)
ceasa_it <- ceasa_raw |> inner_join(mapa, by = c("id" = "produto_ceasa")) |>
  filter(preco > 0) |>
  mutate(preco = ifelse(und == "CX" & grepl("CX30DZ", id), preco / 30, preco),   # ovos: caixa de 30 dúzias -> dúzia
         und   = ifelse(und == "CX" & grepl("CX30DZ", id), "DZ", und))
# unidade do boletim: KG = quilo; DZ = dúzia (pés/maços nas folhosas); UND = unidade
nome_und <- c(KG = "R$/kg", DZ = "R$/dúzia", UND = "R$/unid.", MOL = "R$/molho", BDJ = "R$/bandeja")
nivel_ceasa <- function(a, s) {
  u <- names(sort(table(a$und), decreasing = TRUE))[1]          # unidade mais comum no subitem
  list(valor = median(a$preco[a$und == u]), unid = unname(nome_und[u]))
}
ord_ceasa <- unique(mapa$subitem)
ceasa <- encadeia(ceasa_it, ord_ceasa, nivel_ceasa)

# ---- ANP (Levantamento de Preços de Combustíveis, resumo semanal) -----------
PASTA_ANP <- file.path(PASTA, "Base ANP"); dir.create(PASTA_ANP, showWarnings = FALSE)
ARQ_ANP   <- file.path(PASTA_ANP, "anp_semanal.csv")
UA <- add_headers(`User-Agent` = "Mozilla/5.0 (Windows NT 10.0; Win64; x64)")
pag <- tryCatch(content(GET("https://www.gov.br/anp/pt-br/assuntos/precos-e-defesa-da-concorrencia/precos/levantamento-de-precos-de-combustiveis-ultimas-semanas-pesquisadas",
                            UA, config(ssl_options = 2), timeout(90)), as = "text", encoding = "UTF-8"),
                error = function(e) "")
links <- unique(regmatches(pag, gregexpr("https://[^\"]+resumo_semanal_lpc_[^\"]+\\.xlsx", pag))[[1]])
anp <- if (file.exists(ARQ_ANP)) read.csv2(ARQ_ANP, fileEncoding = "UTF-8", stringsAsFactors = FALSE) else NULL
if (!is.null(anp)) {
  anp <- anp[!anp$arquivo %in% anp$arquivo[is.na(anp$data) | anp$data == ""], ]  # reprocessa arquivos sem data
  anp$data <- as.Date(anp$data)
}
novos <- setdiff(basename(links), unique(anp$arquivo))
para_data <- function(v) {          # a data vem como número (serial do Excel), data ou texto dd/mm/aaaa
  v <- as.character(v); out <- as.Date(rep(NA_character_, length(v)))
  n <- suppressWarnings(as.numeric(v)); i <- !is.na(n)
  out[i] <- as.Date(n[i], origin = "1899-12-30")
  out[!i] <- as.Date(v[!i], tryFormats = c("%Y-%m-%d", "%d/%m/%Y"), optional = TRUE)
  out
}
PRODUTOS_ANP <- c("GASOLINA COMUM" = "5104001.Gasolina", "ETANOL HIDRATADO" = "5104002.Etanol",
                  "OLEO DIESEL" = "5104003.Óleo diesel", "GNV" = "5104005.Gás veicular",
                  "GLP" = "2201004.Gás de botijão")
le_aba <- function(f, aba) {
  x <- suppressMessages(read_excel(f, sheet = aba, col_names = FALSE))
  h <- which(apply(x, 1, function(r) any(r %in% "PRODUTO")))[1]
  names(x) <- as.character(unlist(x[h, ])); x <- x[-(1:h), ]
  x
}
for (lk in links[basename(links) %in% novos]) {
  tmp <- tempfile(fileext = ".xlsx")
  ok <- tryCatch({ GET(lk, UA, config(ssl_options = 2), write_disk(tmp, overwrite = TRUE), timeout(120)); TRUE },
                 error = function(e) FALSE)
  if (!ok) next
  br <- le_aba(tmp, "BRASIL") |> mutate(local = "Brasil")
  mu <- le_aba(tmp, "MUNICIPIOS") |> filter(`MUNICÍPIO` == "PORTO ALEGRE") |> mutate(local = "Porto Alegre")
  d <- bind_rows(br, mu) |>
    transmute(arquivo = basename(lk),
              data = para_data(`DATA FINAL`),
              local, produto = PRODUTO, preco = as.numeric(`PREÇO MÉDIO REVENDA`)) |>
    filter(produto %in% names(PRODUTOS_ANP))
  anp <- bind_rows(anp, d)
  cat("ANP: incluído", basename(lk), "\n")
}
if (!is.null(anp)) {
  anp <- anp |> mutate(data = as.Date(data)) |> distinct(data, local, produto, .keep_all = TRUE) |> arrange(data)
  write.csv2(anp, ARQ_ANP, row.names = FALSE, fileEncoding = "UTF-8")
}

# ---- Excel ------------------------------------------------------------------
wb <- createWorkbook()
st_cab  <- createStyle(textDecoration = "bold", fgFill = "#D9E1F2", border = "bottom")
st_data <- createStyle(numFmt = "dd/mm/yyyy", textDecoration = "bold", fgFill = "#D9E1F2", border = "bottom", halign = "center")
st_num  <- createStyle(numFmt = "0.00")
st_var  <- createStyle(numFmt = "0.00", fontColour = "#1F4E79", textDecoration = "bold")

var_ult <- function(m) {
  if (ncol(m) < 2) return(rep(NA_real_, nrow(m)))
  100 * (m[, ncol(m)] / m[, ncol(m) - 1] - 1)
}

aba_fonte <- function(nome, m, linha0 = 1) {
  if (!nome %in% names(wb)) addWorksheet(wb, nome)
  datas <- as.Date(colnames(m))
  unid <- attr(m, "unid"); if (is.null(unid)) unid <- rep(NA_character_, nrow(m))
  # layout definido pelo usuário em 15/12/2026: Data | Unid. | semanas (sem coluna var. %)
  writeData(wb, nome, data.frame(a = "Data", b = "Unid."), startRow = linha0, colNames = FALSE)
  for (j in seq_along(datas)) writeData(wb, nome, datas[j], startRow = linha0, startCol = 2 + j)
  addStyle(wb, nome, st_cab, rows = linha0, cols = 1:2)
  addStyle(wb, nome, st_data, rows = linha0, cols = 2 + seq_along(datas))
  corpo <- data.frame(item = rownames(m), unid = unname(unid), m, check.names = FALSE)
  writeData(wb, nome, corpo, startRow = linha0 + 1, colNames = FALSE)
  addStyle(wb, nome, st_num, rows = linha0 + seq_len(nrow(m)), cols = 2 + seq_along(datas), gridExpand = TRUE)
  setColWidths(wb, nome, cols = 1:2, widths = c(36, 10)); setColWidths(wb, nome, cols = 2 + seq_along(datas), widths = 11)
  freezePane(wb, nome, firstActiveRow = linha0 + 1, firstActiveCol = 3)
}

# só os subitens com algum preço em cada fonte (como nas abas antigas)
tem <- function(m) {
  r <- m[rowSums(!is.na(m)) > 0, , drop = FALSE]
  attr(r, "unid") <- attr(m, "unid")[rownames(r)]
  r
}
aba_fonte("Zaffari_", tem(zaf))
aba_fonte("Pão de Açucar_", tem(pa))
aba_fonte("Ceasa_", tem(ceasa))

if (!is.null(anp) && nrow(anp)) {
  SEMANAS_ANP <- 60                 # semanas mostradas na aba (a base guarda todo o histórico)
  bloco <- function(loc) {
    x <- anp[anp$local == loc & !is.na(anp$data), ]
    datas <- tail(sort(unique(x$data)), SEMANAS_ANP)
    x <- x[x$data %in% datas, ]
    m <- matrix(NA_real_, length(PRODUTOS_ANP), length(datas),
                dimnames = list(unname(PRODUTOS_ANP), format(datas)))
    for (i in seq_len(nrow(x))) m[PRODUTOS_ANP[[x$produto[i]]], format(x$data[i])] <- x$preco[i]
    attr(m, "unid") <- c("R$/litro", "R$/litro", "R$/litro", "R$/m³", "R$/13 kg")
    m
  }
  addWorksheet(wb, "ANP_ Combustíveis")
  writeData(wb, "ANP_ Combustíveis", "Brasil - preço médio de revenda (ANP)", startRow = 1)
  aba_fonte("ANP_ Combustíveis", bloco("Brasil"), linha0 = 2)   # Porto Alegre segue na base (Base ANP/anp_semanal.csv)
  addStyle(wb, "ANP_ Combustíveis", createStyle(textDecoration = "bold"), rows = 1, cols = 1)
  freezePane(wb, "ANP_ Combustíveis", firstActiveRow = 3, firstActiveCol = 3)
}

addWorksheet(wb, "Notas")
writeData(wb, "Notas", data.frame(Notas = c(
  "Zaffari e Pão de Açúcar: preço de referência encadeado por subitem. 1ª semana = mediana do preço numa única unidade por subitem (coluna Unid.): R$/kg ou R$/L quando a maioria dos produtos tem peso/volume; ovos em R$/dúzia; demais em R$/unid. Depois, preço anterior x variação média (geométrica) dos MESMOS produtos nas duas semanas.",
  "Ceasa/RS (Porto Alegre): mesmo encadeamento sobre o preço MAIS FREQUENTE dos boletins diários; 1ª data = mediana dos produtos do subitem na unidade do boletim (KG, dúzia, unidade); ovos convertidos de caixa de 30 dúzias para dúzia.",
  "ANP: preço médio de revenda do Levantamento de Preços de Combustíveis, Brasil (semana terminada na data da coluna).",
  "Pão de Açúcar: loja da API = STORE_ID em coleta_pao_de_acucar.R (provisória: 461).",
  paste("Gerado em", format(Sys.time(), "%d/%m/%Y %H:%M"), "por resumo_coletas.R"))))
setColWidths(wb, "Notas", cols = 1, widths = 160)

antes <- file.mtime(ARQ_XLSX)
suppressWarnings(saveWorkbook(wb, ARQ_XLSX, overwrite = TRUE))
if (!is.na(antes) && identical(file.mtime(ARQ_XLSX), antes)) {
  # arquivo aberto no Excel (bloqueado): salva uma cópia com o horário no nome
  ARQ_XLSX <- sub("\\.xlsx$", paste0(" (cópia ", format(Sys.time(), "%H%M"), ").xlsx"), ARQ_XLSX)
  saveWorkbook(wb, ARQ_XLSX, overwrite = TRUE)
  cat("ATENÇÃO: o Excel principal está aberto/bloqueado. Salvei uma cópia:", ARQ_XLSX, "\n")
} else cat("Excel salvo:", ARQ_XLSX, "\n")
cat("Semanas - Zaffari:", ncol(zaf), "| Pão de Açúcar:", ncol(pa), "| Ceasa:", ncol(ceasa),
    "| ANP:", if (is.null(anp)) 0 else length(unique(anp$data)), "\n")

# resumo para a página (GitHub Pages): data de geração e última semana de cada fonte
ult_data <- function(m) if (length(m) && ncol(m)) format(as.Date(colnames(m)[ncol(m)]), "%d/%m/%Y") else ""
ult_anp  <- if (is.null(anp)) "" else format(max(anp$data, na.rm = TRUE), "%d/%m/%Y")
writeLines(sprintf('{"gerado_em":"%s","zaffari":"%s","pao_de_acucar":"%s","ceasa":"%s","anp":"%s","n_zaffari":%d,"n_pao_de_acucar":%d,"n_ceasa":%d}',
                   format(Sys.time(), "%d/%m/%Y %H:%M", tz = "America/Sao_Paulo"), ult_data(zaf), ult_data(pa), ult_data(ceasa), ult_anp,
                   sum(rowSums(!is.na(zaf)) > 0), sum(rowSums(!is.na(pa)) > 0), sum(rowSums(!is.na(ceasa)) > 0)),
           file.path(PASTA, "atualizacao.json"), useBytes = TRUE)
