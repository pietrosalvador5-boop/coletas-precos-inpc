# =============================================================================
# Coleta semanal de preços - Pão de Açúcar (API de busca do GPA)
# Alimentação no domicílio - subitens do INPC
#
# Fluxo:
#   1. Para cada subitem de termos_busca.csv, busca os termos na API do site
#      (até MAX_PAGINAS páginas de 21 produtos por termo).
#   2. Classifica cada produto no subitem pelas regras incluir/excluir
#      (aplicadas ao nome do produto em minúsculas e sem acento).
#   3. Salva a base bruta da semana em "Base Pão de Açúcar/PA_<data>.csv".
#   4. Calcula, por subitem, a variação contra a coleta anterior comparando
#      o MESMO produto (média geométrica das razões de preço = Jevons).
#   5. Atualiza "Coleta automática Pão de Açúcar.xlsx".
#
# Para ajustar o que entra em cada subitem, edite termos_busca.csv
# (separador ";"; regras são expressões regulares sem acento).
# =============================================================================

suppressPackageStartupMessages({
  library(httr)
  library(jsonlite)
  library(dplyr)
  library(openxlsx)
})

# ---- Parâmetros -------------------------------------------------------------
PASTA       <- Sys.getenv("PASTA_COLETAS", "Z:/ASSEC/Modelos de Previsão/1_INPC/1_PROJEÇÕES/2_Análises/2_Alta frequência/Coletas/Coleta automática")
STORE_ID    <- 461          # loja do Pão de Açúcar - padrão fixo da série (não trocar sem quebrar a comparação semanal)
MAX_PAGINAS <- 5            # páginas por termo (21 produtos por página)
PAUSA       <- 0.4          # segundos entre requisições
DATA_COLETA <- Sys.Date()

PASTA_BASE  <- file.path(PASTA, "Base Pão de Açúcar")
ARQ_TERMOS  <- file.path(PASTA, "termos_busca.csv")
ARQ_XLSX    <- file.path(PASTA, "Coleta automática Pão de Açúcar.xlsx")
ARQ_RESUMO  <- file.path(PASTA_BASE, "resumo_semanal_PA.csv")
dir.create(PASTA_BASE, showWarnings = FALSE, recursive = TRUE)

# ---- Funções auxiliares -----------------------------------------------------
normaliza <- function(x) {
  x <- tolower(iconv(x, from = "UTF-8", to = "ASCII//TRANSLIT"))
  x <- gsub("[^a-z0-9,. ]", " ", x)
  gsub("\\s+", " ", trimws(x))
}

# Quantidade da embalagem em kg ou L, a partir do nome
# ("Pacote 1kg", "500g", "Caixa 1L", "6 Unidades 350ml", "Granel 600g (Aprox...)")
quantidade <- function(nome) {
  n <- normaliza(nome)
  out <- rep(NA_real_, length(n)); und <- rep(NA_character_, length(n))
  re <- "(\\d+(?:[.,]\\d+)?)\\s*(kg|g|gr|ml|l|lt|litro|litros)(?![a-z])"
  for (i in seq_along(n)) {
    m <- regmatches(n[i], gregexpr(re, n[i], perl = TRUE))[[1]]
    if (!length(m) && grepl("(^| )kg( |$)", n[i])) { out[i] <- 1; und[i] <- "kg"; next }   # "... Kg" sem número = 1 kg
    if (!length(m)) next
    m <- m[1]
    v <- as.numeric(sub(",", ".", sub(re, "\\1", m, perl = TRUE)))
    u <- sub(re, "\\2", m, perl = TRUE)
    if (u %in% c("g", "gr"))  { v <- v / 1000; u <- "kg" }
    if (u == "ml")            { v <- v / 1000; u <- "l" }
    if (u %in% c("lt", "litro", "litros")) u <- "l"
    # multipacks: "6 unidades", "c/ 12", "12x"
    k <- regmatches(n[i], regexpr("(\\d+)\\s*(unidades|un|x)( |$)", n[i], perl = TRUE))
    mult <- if (length(k)) as.numeric(sub("^(\\d+).*", "\\1", k)) else 1
    if (is.na(mult) || mult < 1 || mult > 48) mult <- 1
    out[i] <- v * mult; und[i] <- u
  }
  data.frame(qtd = out, und = und)
}

busca_gpa <- function(termo, pagina) {
  corpo <- list(terms = termo, page = pagina, sortBy = "relevance",
                resultsPerPage = 21, allowRedirect = TRUE, storeId = STORE_ID,
                department = "ecom", customerPlus = FALSE, partner = "linx")   # sem preço de clube (IBGE: só descontos abertos ao público)
  resp <- RETRY("POST", "https://api.vendas.gpa.digital/pa/search/search",
    add_headers(`User-Agent` = "Mozilla/5.0 (Windows NT 10.0; Win64; x64)",
                Origin = "https://www.paodeacucar.com",
                Referer = "https://www.paodeacucar.com/"),
    body = corpo, encode = "json",
    config(ssl_options = 2),                 # sem checagem de revogação (rede corporativa)
    times = 3, pause_base = 2, quiet = TRUE, terminate_on = c(400, 404))
  if (status_code(resp) != 200) return(NULL)
  fromJSON(content(resp, as = "text", encoding = "UTF-8"), simplifyVector = FALSE)
}

extrai <- function(js) {
  if (is.null(js) || !length(js$products)) return(NULL)
  bind_rows(lapply(js$products, function(p) {
    data.frame(
      id         = as.character(p$id %||% NA),
      sku        = as.character(p$sku %||% NA),
      nome       = p$name %||% NA_character_,
      marca      = if (is.list(p$brand)) (p$brand$name %||% NA_character_) else (p$brand %||% NA_character_),
      # IBGE: desconto só vale se for para qualquer consumidor, numa compra individual.
      # Promoção só no app ou do tipo "leve X pague Y" -> usa o preço cheio (priceFrom).
      preco      = {
        pr <- p$productPromotions %||% list()
        restrita <- any(vapply(pr, function(x) isTRUE(x$appExclusive) ||
                                 (!is.null(x$promotionQuantityBuy) && x$promotionQuantityBuy > 1), logical(1)))
        if (restrita && !is.null(p$priceFrom)) as.numeric(p$priceFrom) else as.numeric(p$price %||% NA)
      },
      preco_de   = as.numeric(p$priceFrom %||% NA),
      promocao   = !is.null(p$productPromotion),
      estoque    = isTRUE(p$stock),
      peso_var   = isTRUE(p$variableWeight),
      url        = p$urlDetails %||% NA_character_,
      stringsAsFactors = FALSE)
  }))
}

# ---- 1. Coleta --------------------------------------------------------------
termos <- read.csv2(ARQ_TERMOS, stringsAsFactors = FALSE, encoding = "UTF-8",
                    fileEncoding = "UTF-8", na.strings = "")
termos[is.na(termos)] <- ""

lista_termos <- unique(unlist(strsplit(termos$termos, "\\|")))
lista_termos <- trimws(lista_termos[lista_termos != ""])

# Base bruta do dia (tudo o que a API devolveu). Se já existir, reaproveita:
# para reclassificar depois de editar termos_busca.csv sem coletar de novo.
arq_bruto <- file.path(PASTA_BASE, paste0("PA_bruto_", format(DATA_COLETA), ".csv"))
bruto_ant <- NULL
if (file.exists(arq_bruto)) {
  cat("Reaproveitando a coleta bruta de hoje:", basename(arq_bruto), "\n")
  bruto_ant <- read.csv2(arq_bruto, stringsAsFactors = FALSE, fileEncoding = "UTF-8",
                         colClasses = c(id = "character", sku = "character"))
  bruto_ant$promocao <- as.logical(bruto_ant$promocao); bruto_ant$estoque <- as.logical(bruto_ant$estoque)
  bruto_ant$peso_var <- as.logical(bruto_ant$peso_var)
  # só busca termos novos (incluídos em termos_busca.csv depois da coleta de hoje)
  lista_termos <- setdiff(lista_termos, unique(bruto_ant$termo))
}
if (length(lista_termos)) {
  cat("Coletando", length(lista_termos), "termos na loja", STORE_ID, "...\n")
  brutos <- list(bruto_ant)
  for (t in lista_termos) {
    for (pg in seq_len(MAX_PAGINAS)) {
      js <- tryCatch(busca_gpa(t, pg), error = function(e) NULL)
      Sys.sleep(PAUSA)
      d <- extrai(js)
      if (is.null(d)) break
      d$termo <- t
      brutos[[length(brutos) + 1]] <- d
      if (pg >= (js$totalPages %||% 1)) break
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
# Exclusão geral (vale para todos os subitens): pet, kits, pratos prontos etc.
EXCLUI_GERAL <- "\\b(caes|gatos|cachorro|racao|pet|petisco|suplemento|marmita|combo|kit|sanduiche|salgadinho)\\b|alimento para|massa de modelar|acucareiro|play.?doh"

bruto$nome_n <- normaliza(bruto$nome)
classif <- bind_rows(lapply(seq_len(nrow(termos)), function(i) {
  inc <- termos$incluir[i]; exc <- termos$excluir[i]
  ok <- grepl(inc, bruto$nome_n, perl = TRUE) & !grepl(EXCLUI_GERAL, bruto$nome_n, perl = TRUE)
  if (nzchar(exc)) ok <- ok & !grepl(exc, bruto$nome_n, perl = TRUE)
  if (!any(ok)) return(NULL)
  cbind(subitem = termos$subitem[i], bruto[ok, ])
}))

q <- quantidade(classif$nome)
base <- classif |>
  mutate(data = DATA_COLETA, loja = STORE_ID,
         qtd = q$qtd, und = q$und,
         preco_por_kg_l = ifelse(!is.na(qtd) & qtd > 0, preco / qtd, NA_real_)) |>
  select(data, loja, subitem, id, sku, nome, marca, preco, preco_de, promocao,
         estoque, peso_var, qtd, und, preco_por_kg_l, termo, url)

arq_semana <- file.path(PASTA_BASE, paste0("PA_", format(DATA_COLETA), ".csv"))
write.csv2(base, arq_semana, row.names = FALSE, fileEncoding = "UTF-8")
cat("Base da semana salva em", arq_semana, "\n")

# ---- 3. Variação contra a coleta anterior (mesmo produto) --------------------
anteriores <- sort(list.files(PASTA_BASE, pattern = "^PA_\\d{4}-\\d{2}-\\d{2}\\.csv$", full.names = TRUE))
anteriores <- anteriores[anteriores != arq_semana]
anteriores <- anteriores[as.Date(sub(".*PA_(.*)\\.csv", "\\1", anteriores)) < DATA_COLETA]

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
    filter(razao > 0.5, razao < 2)              # descarta saltos extremos (troca de embalagem etc.)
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

# histórico de resumos (substitui a mesma data se rodar de novo)
hist <- if (file.exists(ARQ_RESUMO)) read.csv2(ARQ_RESUMO, stringsAsFactors = FALSE, fileEncoding = "UTF-8") else NULL
if (!is.null(hist)) hist <- hist |> mutate(data = as.Date(data)) |> filter(data != DATA_COLETA)
hist <- bind_rows(hist, resumo) |> arrange(data, subitem)
write.csv2(hist, ARQ_RESUMO, row.names = FALSE, fileEncoding = "UTF-8")

# ---- 4. Excel ---------------------------------------------------------------
larga <- function(col) {
  w <- hist |> select(subitem, data, valor = all_of(col)) |>
    tidyr_pivot(col)
  w
}
tidyr_pivot <- function(df, col) {
  datas <- sort(unique(df$data))
  out <- data.frame(subitem = termos$subitem, stringsAsFactors = FALSE)
  for (d in seq_along(datas)) {
    x <- df[df$data == datas[d], c("subitem", "valor")]
    out[[format(datas[d], "%d/%m/%Y")]] <- x$valor[match(out$subitem, x$subitem)]
  }
  out
}

wb <- createWorkbook()
est_cab <- createStyle(textDecoration = "bold", fgFill = "#D9E1F2", border = "bottom")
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
