# =============================================================================
# Coleta semanal de preços - Zaffari (API pública VTEX do site)
# Alimentação no domicílio - subitens do INPC
#
# Mesmo fluxo do coleta_pao_de_acucar.R e mesma tabela termos_busca.csv:
#   1. Busca cada termo na API (até MAX_PAGINAS páginas de 50 produtos).
#   2. Classifica nos subitens pelas regras incluir/excluir.
#   3. Salva "Base Zaffari/ZAF_bruto_<data>.csv" (tudo) e "ZAF_<data>.csv" (classificado).
#   4. Variação contra a coleta anterior comparando o MESMO produto (Jevons).
#   5. Atualiza "Coleta automática Zaffari.xlsx".
#
# Produtos vendidos por peso (unidade "kg" na API): o preço da API já é por kg;
# o preço da peça = preço/kg x peso médio (unitMultiplier).
# Se a base bruta do dia já existir, o script só reclassifica (não recoleta).
# =============================================================================

suppressPackageStartupMessages({
  library(httr)
  library(jsonlite)
  library(dplyr)
  library(openxlsx)
})

# ---- Parâmetros -------------------------------------------------------------
PASTA       <- Sys.getenv("PASTA_COLETAS", "Z:/ASSEC/Modelos de Previsão/1_INPC/1_PROJEÇÕES/2_Análises/2_Alta frequência/Coletas/Coleta automática")
MAX_PAGINAS <- 2            # páginas por termo (50 produtos por página)
PAUSA       <- 0.3          # segundos entre requisições
DATA_COLETA <- Sys.Date()

PASTA_BASE  <- file.path(PASTA, "Base Zaffari")
ARQ_TERMOS  <- file.path(PASTA, "termos_busca.csv")
ARQ_XLSX    <- file.path(PASTA, "Coleta automática Zaffari.xlsx")
ARQ_RESUMO  <- file.path(PASTA_BASE, "resumo_semanal_ZAF.csv")
dir.create(PASTA_BASE, showWarnings = FALSE, recursive = TRUE)

# Exclusão geral (vale para todos os subitens): pet, kits, pratos prontos etc.
EXCLUI_GERAL <- "\\b(caes|gatos|cachorro|racao|pet|petisco|suplemento|marmita|combo|kit|sanduiche|salgadinho)\\b|alimento para|massa de modelar|acucareiro|play.?doh"

# ---- Funções auxiliares -----------------------------------------------------
normaliza <- function(x) {
  x <- tolower(iconv(x, from = "UTF-8", to = "ASCII//TRANSLIT"))
  x <- gsub("[^a-z0-9,. ]", " ", x)
  gsub("\\s+", " ", trimws(x))
}

# Quantidade da embalagem em kg ou L, a partir do nome
quantidade <- function(nome) {
  n <- normaliza(nome)
  out <- rep(NA_real_, length(n))
  re <- "(\\d+(?:[.,]\\d+)?)\\s*(kg|g|gr|ml|l|lt|litro|litros)(?![a-z])"
  for (i in seq_along(n)) {
    m <- regmatches(n[i], gregexpr(re, n[i], perl = TRUE))[[1]]
    if (!length(m) && grepl("(^| )kg( |$)", n[i])) { out[i] <- 1; next }   # "... Kg" sem número = 1 kg
    if (!length(m)) next
    m <- m[1]
    v <- as.numeric(sub(",", ".", sub(re, "\\1", m, perl = TRUE)))
    u <- sub(re, "\\2", m, perl = TRUE)
    if (u %in% c("g", "gr", "ml")) v <- v / 1000
    k <- regmatches(n[i], regexpr("(\\d+)\\s*(unidades|un|x)( |$)", n[i], perl = TRUE))
    mult <- if (length(k)) as.numeric(sub("^(\\d+).*", "\\1", k)) else 1
    if (is.na(mult) || mult < 1 || mult > 48) mult <- 1
    out[i] <- v * mult
  }
  out
}

busca_zaf <- function(termo, pagina) {
  de <- (pagina - 1) * 50
  resp <- RETRY("GET", "https://www.zaffari.com.br/api/catalog_system/pub/products/search",
    query = list(ft = termo, `_from` = de, `_to` = de + 49),
    add_headers(`User-Agent` = "Mozilla/5.0 (Windows NT 10.0; Win64; x64)"),
    config(ssl_options = 2),                 # sem checagem de revogação (rede corporativa)
    times = 3, pause_base = 2, quiet = TRUE, terminate_on = c(400, 404))
  if (!status_code(resp) %in% c(200, 206)) return(NULL)
  total <- suppressWarnings(as.integer(sub(".*/", "", headers(resp)$resources %||% "")))
  list(dados = fromJSON(content(resp, as = "text", encoding = "UTF-8"), simplifyVector = FALSE),
       total = total)
}

extrai <- function(js) {
  if (is.null(js) || !length(js)) return(NULL)
  bind_rows(lapply(js, function(p) {
    it <- p$items[[1]]; of <- it$sellers[[1]]$commertialOffer
    data.frame(
      id         = as.character(p$productId %||% NA),
      sku        = as.character(it$itemId %||% NA),
      nome       = p$productName %||% NA_character_,
      marca      = p$brand %||% NA_character_,
      categoria  = if (length(p$categories)) p$categories[[1]] else NA_character_,
      unid_venda = it$measurementUnit %||% NA_character_,
      peso_medio = as.numeric(it$unitMultiplier %||% NA),
      preco      = as.numeric(of$Price %||% NA),
      preco_de   = as.numeric(of$ListPrice %||% NA),
      estoque    = isTRUE(of$IsAvailable),
      url        = p$link %||% NA_character_,
      stringsAsFactors = FALSE)
  }))
}

# ---- 1. Coleta --------------------------------------------------------------
termos <- read.csv2(ARQ_TERMOS, stringsAsFactors = FALSE, encoding = "UTF-8",
                    fileEncoding = "UTF-8", na.strings = "")
termos[is.na(termos)] <- ""
lista_termos <- unique(trimws(unlist(strsplit(termos$termos, "\\|"))))
lista_termos <- lista_termos[lista_termos != ""]

arq_bruto <- file.path(PASTA_BASE, paste0("ZAF_bruto_", format(DATA_COLETA), ".csv"))
bruto_ant <- NULL
if (file.exists(arq_bruto)) {
  cat("Reaproveitando a coleta bruta de hoje:", basename(arq_bruto), "\n")
  bruto_ant <- read.csv2(arq_bruto, stringsAsFactors = FALSE, fileEncoding = "UTF-8",
                         colClasses = c(id = "character", sku = "character"))
  bruto_ant$estoque <- as.logical(bruto_ant$estoque)
  # só busca termos novos (incluídos em termos_busca.csv depois da coleta de hoje)
  lista_termos <- setdiff(lista_termos, unique(bruto_ant$termo))
}
if (length(lista_termos)) {
  cat("Coletando", length(lista_termos), "termos no Zaffari ...\n")
  brutos <- list(bruto_ant)
  for (t in lista_termos) {
    for (pg in seq_len(MAX_PAGINAS)) {
      r <- tryCatch(busca_zaf(t, pg), error = function(e) NULL)
      Sys.sleep(PAUSA)
      d <- extrai(r$dados)
      if (is.null(d)) break
      d$termo <- t
      brutos[[length(brutos) + 1]] <- d
      if (is.na(r$total) || pg * 50 >= r$total) break
    }
    cat(".")
  }
  cat("\n")
  bruto <- bind_rows(brutos) |> distinct(id, .keep_all = TRUE)
  write.csv2(bruto, arq_bruto, row.names = FALSE, fileEncoding = "UTF-8")
} else {
  bruto <- bruto_ant
}
cat("Produtos distintos coletados:", nrow(bruto), "\n")

# ---- 2. Classificação nos subitens -----------------------------------------
bruto$nome_n <- normaliza(bruto$nome)
classif <- bind_rows(lapply(seq_len(nrow(termos)), function(i) {
  inc <- termos$incluir[i]; exc <- termos$excluir[i]
  ok <- grepl(inc, bruto$nome_n, perl = TRUE) & !grepl(EXCLUI_GERAL, bruto$nome_n, perl = TRUE)
  if (nzchar(exc)) ok <- ok & !grepl(exc, bruto$nome_n, perl = TRUE)
  if (!any(ok)) return(NULL)
  cbind(subitem = termos$subitem[i], bruto[ok, ])
}))

por_kg <- tolower(classif$unid_venda) == "kg"
qtd <- quantidade(classif$nome)
base <- classif |>
  mutate(data = DATA_COLETA,
         preco_peca = ifelse(por_kg, round(preco * peso_medio, 2), preco),
         qtd = ifelse(por_kg, peso_medio, qtd),
         preco_por_kg_l = ifelse(por_kg, preco, ifelse(!is.na(qtd) & qtd > 0, preco / qtd, NA_real_)),
         promocao = !is.na(preco_de) & preco_de > preco + 0.001) |>
  select(data, subitem, id, sku, nome, marca, categoria, unid_venda, preco, preco_de,
         promocao, preco_peca, qtd, preco_por_kg_l, estoque, termo, url)

arq_semana <- file.path(PASTA_BASE, paste0("ZAF_", format(DATA_COLETA), ".csv"))
write.csv2(base, arq_semana, row.names = FALSE, fileEncoding = "UTF-8")
cat("Base da semana salva em", arq_semana, "\n")

# ---- 3. Variação contra a coleta anterior (mesmo produto) --------------------
anteriores <- sort(list.files(PASTA_BASE, pattern = "^ZAF_\\d{4}-\\d{2}-\\d{2}\\.csv$", full.names = TRUE))
anteriores <- anteriores[as.Date(sub(".*ZAF_(.*)\\.csv", "\\1", anteriores)) < DATA_COLETA]

# preço comparado: por kg para itens de peso (o peso médio da peça varia), senão preço da embalagem
atual <- base |> filter(estoque, !is.na(preco), preco > 0)

resumo <- atual |>
  group_by(subitem) |>
  summarise(n_produtos = n_distinct(id),
            preco_mediano_kg_l = median(preco_por_kg_l, na.rm = TRUE),
            perc_promocao = 100 * mean(promocao),
            .groups = "drop")

if (length(anteriores)) {
  arq_ant <- tail(anteriores, 1)
  ant <- read.csv2(arq_ant, stringsAsFactors = FALSE, fileEncoding = "UTF-8",
                   colClasses = c(id = "character", sku = "character")) |>
    filter(estoque %in% c(TRUE, "TRUE"), !is.na(preco), preco > 0) |>
    select(subitem, id, preco_ant = preco)
  par <- atual |>
    select(subitem, id, preco) |>
    inner_join(ant, by = c("subitem", "id")) |>
    mutate(razao = preco / preco_ant) |>
    filter(razao > 0.5, razao < 2)
  var <- par |>
    group_by(subitem) |>
    summarise(n_pareados = n(),
              var_semanal_pct = 100 * (exp(mean(log(razao))) - 1),
              .groups = "drop")
  resumo <- resumo |> left_join(var, by = "subitem")
  cat("Comparado com", basename(arq_ant), "\n")
} else {
  resumo$n_pareados <- NA_integer_; resumo$var_semanal_pct <- NA_real_
  cat("Primeira coleta: sem variação semanal ainda.\n")
}

resumo <- termos |> select(subitem) |> left_join(resumo, by = "subitem") |>
  mutate(data = DATA_COLETA, .before = 1)

hist <- if (file.exists(ARQ_RESUMO)) read.csv2(ARQ_RESUMO, stringsAsFactors = FALSE, fileEncoding = "UTF-8") else NULL
if (!is.null(hist)) hist <- hist |> mutate(data = as.Date(data)) |> filter(data != DATA_COLETA)
hist <- bind_rows(hist, resumo) |> arrange(data, subitem)
write.csv2(hist, ARQ_RESUMO, row.names = FALSE, fileEncoding = "UTF-8")

# ---- 4. Excel ---------------------------------------------------------------
larga <- function(col) {
  df <- hist |> select(subitem, data, valor = all_of(col))
  out <- data.frame(subitem = termos$subitem, stringsAsFactors = FALSE)
  for (d in sort(unique(df$data))) {
    x <- df[df$data == d, ]
    out[[format(as.Date(d, origin = "1970-01-01"), "%d/%m/%Y")]] <- x$valor[match(out$subitem, x$subitem)]
  }
  out
}

wb <- createWorkbook()
est_cab <- createStyle(textDecoration = "bold", fgFill = "#FCE4D6", border = "bottom")
abas <- list(
  "Resumo última coleta" = resumo,
  "Var semanal %"        = larga("var_semanal_pct"),
  "Preço mediano kg-L"   = larga("preco_mediano_kg_l"),
  "N produtos"           = larga("n_produtos"),
  "Itens última coleta"  = base)
for (nm in names(abas)) {
  addWorksheet(wb, nm)
  writeData(wb, nm, abas[[nm]], headerStyle = est_cab)
  setColWidths(wb, nm, cols = 1, widths = 40)
  freezePane(wb, nm, firstRow = TRUE, firstCol = TRUE)
}
saveWorkbook(wb, ARQ_XLSX, overwrite = TRUE)
cat("Excel atualizado:", ARQ_XLSX, "\n")

cobertos <- sum(!is.na(resumo$n_produtos))
cat(sprintf("Subitens com preço: %d de %d\n", cobertos, nrow(resumo)))
cat("Sem produto:", paste(resumo$subitem[is.na(resumo$n_produtos)], collapse = "; "), "\n")
