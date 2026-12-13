# Small helpers shared across the app. Files in R/ are sourced automatically
# by Shiny before app.R. Keep this file ASCII-only (use \u escapes).

`%||%` <- function(a, b) if (is.null(a) || length(a) == 0) b else a

# Normalise free text so that headers/values typed with or without Danish or
# Turkish characters, spaces, punctuation or different casing still match.
normalize_key <- function(x) {
  x <- tolower(trimws(as.character(x)))
  x <- gsub("\u0130", "i", x, fixed = TRUE) # capital dotted I
  x <- gsub("\u00e6", "ae", x, fixed = TRUE)
  x <- chartr(
    "\u0131\u015f\u011f\u00e7\u00f6\u00fc\u00e2\u00ee\u00f8\u00e5\u00e9",
    "isgcouaioae",
    x
  )
  gsub("[^a-z0-9]+", "", x)
}

is_blank <- function(x) is.na(x) | !nzchar(trimws(as.character(x)))

# Parse dates / datetimes in the formats people actually type or export:
#   ISO:        2026-12-05, 2026-12-05 14:03:22, 2026-12-05T14:03:22Z, 2026/12/05
#   Day-first:  05/12/2026, 05.12.2026 14.03.22 (Danish Google Forms export)
#   Month-first (if day_first = FALSE): 12/05/2026 2:03:22
# Returns POSIXct (UTC). Unparseable / impossible dates become NA.
parse_datetime_flexible <- function(x, day_first = TRUE) {
  x <- trimws(as.character(x))
  n <- length(x)
  out <- rep(NA_character_, n)
  if (n == 0) return(as.POSIXct(out, tz = "UTC"))

  date_re <- "^[0-9]+[-/.][0-9]+[-/.][0-9]+"
  has_date <- !is.na(x) & grepl(date_re, x)
  date_part <- sub("^([0-9]+[-/.][0-9]+[-/.][0-9]+).*$", "\\1", x)
  rest <- sub(date_re, "", x)
  time_re <- "^[ T,]+([0-9]{1,2}[:.][0-9]{2}([:.][0-9]{2})?).*$"
  has_time <- !is.na(rest) & grepl(time_re, rest)
  time_part <- sub(time_re, "\\1", rest)

  for (i in which(has_date)) {
    p <- as.integer(strsplit(date_part[i], "[-/.]")[[1]])
    if (nchar(strsplit(date_part[i], "[-/.]")[[1]][1]) == 4) {
      ymd <- p
    } else if (nchar(strsplit(date_part[i], "[-/.]")[[1]][3]) == 4) {
      ymd <- if (day_first) c(p[3], p[2], p[1]) else c(p[3], p[1], p[2])
    } else {
      next
    }
    hms <- c(0L, 0L, 0L)
    if (has_time[i]) {
      tp <- as.integer(strsplit(time_part[i], "[:.]")[[1]])
      hms[seq_along(tp)] <- tp
    }
    out[i] <- sprintf("%04d-%02d-%02d %02d:%02d:%02d", ymd[1], ymd[2], ymd[3], hms[1], hms[2], hms[3])
  }
  res <- as.POSIXct(out, format = "%Y-%m-%d %H:%M:%S", tz = "UTC")
  # as.POSIXct silently rolls over some invalid dates; reject those.
  ok <- !is.na(res)
  ok[ok] <- format(res[ok], "%Y-%m-%d %H:%M:%S", tz = "UTC") == out[ok]
  res[!ok] <- NA

  # Excel / Google Sheets serial numbers (days since 1899-12-30, fraction =
  # time of day), e.g. "45717" or "46341.62097722222". Only plausible dates
  # (1927-2173) are accepted so that other numbers are still rejected.
  serial <- !is.na(x) & grepl("^[0-9]+(\\.[0-9]+)?$", x)
  if (any(serial)) {
    v <- as.numeric(x[serial])
    v[v < 10000 | v > 100000] <- NA
    res[serial] <- as.POSIXct(round((v - 25569) * 86400), origin = "1970-01-01", tz = "UTC")
  }
  res
}

# "9.0" -> "9" (numbers that went through a spreadsheet as floats).
strip_integer_float <- function(x) sub("^([0-9]+)\\.0+$", "\\1", trimws(as.character(x)))

parse_date_flexible <- function(x, day_first = TRUE) {
  as.Date(parse_datetime_flexible(x, day_first), tz = "UTC")
}

# Read CSV/TSV (auto-detected delimiter, UTF-8 with or without BOM) or XLSX.
read_permit_file <- function(path, name = basename(path)) {
  if (grepl("\\.xlsx?$", name, ignore.case = TRUE)) {
    if (!requireNamespace("readxl", quietly = TRUE)) {
      stop("Reading Excel files requires the 'readxl' package. Please save the sheet as CSV.")
    }
    # Let readxl detect types so date cells arrive as dates (with
    # col_types = "text" they become serial numbers like "45717"), then turn
    # everything into text ourselves.
    df <- readxl::read_excel(path, guess_max = 100000, .name_repair = "minimal")
    df[] <- lapply(df, function(v) {
      out <- if (inherits(v, c("POSIXt", "Date"))) {
        format(as.POSIXct(v, tz = "UTC"), "%Y-%m-%d %H:%M:%S", tz = "UTC")
      } else if (is.numeric(v)) {
        vapply(v, function(n) as.character(n), "")
      } else {
        as.character(v)
      }
      out[is.na(v)] <- NA
      out
    })
    return(as.data.frame(df, stringsAsFactors = FALSE, check.names = FALSE))
  }
  first <- readLines(path, n = 1, warn = FALSE, encoding = "UTF-8")
  if (!length(first)) stop("The file is empty.")
  first <- sub("^\ufeff", "", first)
  counts <- vapply(c(",", ";", "\t"), function(s) lengths(regmatches(first, gregexpr(s, first, fixed = TRUE))), 0L)
  sep <- names(counts)[which.max(counts)]
  utils::read.csv(
    path, sep = sep, colClasses = "character", check.names = FALSE,
    fileEncoding = "UTF-8-BOM", na.strings = character(), strip.white = TRUE,
    stringsAsFactors = FALSE
  )
}

# UTF-8 CSV with BOM so that Excel shows Danish/Turkish characters correctly.
write_csv_utf8 <- function(df, path) {
  con <- file(path, open = "w", encoding = "UTF-8")
  on.exit(close(con))
  cat("\ufeff", file = con)
  utils::write.table(df, con, sep = ",", row.names = FALSE, qmethod = "double", na = "")
}

month_start <- function(x) as.Date(format(x, "%Y-%m-01"))
