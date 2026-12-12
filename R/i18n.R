# Localisation. All UI strings live in i18n/translations.csv with one column
# per language (key, en, da, tr, ...). To add a language, add a column and an
# entry to LANGUAGES. Empty cells fall back to English.
# Placeholders use {name} and are filled via t("key", name = value).

LANGUAGES <- c("English" = "en", "Dansk" = "da", "T\u00fcrk\u00e7e" = "tr")

load_translations <- function(path) {
  tbl <- utils::read.csv(
    path, colClasses = "character", fileEncoding = "UTF-8",
    na.strings = character(), check.names = FALSE, stringsAsFactors = FALSE
  )
  dup <- unique(tbl$key[duplicated(tbl$key)])
  if (length(dup)) stop("Duplicate translation keys: ", paste(dup, collapse = ", "))
  missing <- setdiff(c("key", unname(LANGUAGES)), names(tbl))
  if (length(missing)) stop("Translation table lacks columns: ", paste(missing, collapse = ", "))
  tbl
}

translate <- function(tbl, lang, key, ...) {
  if (!lang %in% names(tbl)) lang <- "en"
  i <- match(key, tbl$key)
  out <- ifelse(is.na(i), key, tbl[[lang]][i])
  fallback <- !is.na(i) & !nzchar(out)
  out[fallback] <- tbl$en[i[fallback]]
  args <- list(...)
  for (nm in names(args)) {
    out <- gsub(paste0("{", nm, "}"), paste(args[[nm]], collapse = ", "), out, fixed = TRUE)
  }
  out
}

make_translator <- function(tbl, lang) {
  force(tbl)
  force(lang)
  function(key, ...) translate(tbl, lang, key, ...)
}

# Locale-aware number formatting driven by translation keys.
fmt_num <- function(x, t, digits = 1) {
  ifelse(
    is.na(x), t("not_available"),
    formatC(x, format = "f", digits = digits, decimal.mark = t("decimal_mark"), big.mark = "")
  )
}

fmt_pct <- function(x, t, digits = 0) {
  out <- vapply(x, function(v) {
    if (is.na(v)) return(t("not_available"))
    t("percent_format", x = formatC(100 * v, format = "f", digits = digits, decimal.mark = t("decimal_mark")))
  }, "")
  unname(out)
}

subtype_label <- function(codes, t) {
  out <- t(paste0("subtype_", codes, recycle0 = TRUE))
  paste0(out, ifelse(codes == "unknown", "", paste0(" (", codes, ")")), recycle0 = TRUE)
}

decision_labels <- function(t) stats::setNames(t(paste0("decision_", DECISIONS)), DECISIONS)
