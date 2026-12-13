# Data schema: canonical columns, permit codes, aliases, validation and
# derived waiting-time fields. Keep ASCII-only; human-readable labels live in
# i18n/translations.csv (keys col_*, permit_type_*, subtype_*, decision_*).

# ---- Canonical schema -------------------------------------------------------
#
# answer_timestamp  Date (and optional time) the decision was received.
#                   Required when decision is yes/no; blank while waiting.
# user_id           Pseudonymous respondent id (used to keep latest answer).
# permit_type       Currently only "permanent".
# permit_subtype    Statistics Denmark VAN66P "OPHOLD" code (or its label).
# date_applied      Date the application was submitted.
# decision          yes / no / waiting

SCHEMA_COLUMNS <- c(
  "answer_timestamp", "user_id", "permit_type", "permit_subtype",
  "date_applied", "decision"
)

PERMIT_TYPES <- c("permanent")

# Leaf categories of the OPHOLD variable in Statistics Denmark table VAN66P
# (https://www.statbank.dk/VAN66P). Aggregate codes (50, 5, 49) carry no data
# in the table and are therefore not offered.
PERMIT_SUBTYPES <- data.frame(
  permit_type = "permanent",
  code = c("1", "2", "51", "55", "56", "57", "9", "120"),
  source = "VAN66P",
  stringsAsFactors = FALSE
)

DECISIONS <- c("yes", "no", "waiting")
DECIDED <- c("yes", "no")

# ---- Aliases (matched after normalize_key, so accents/case don't matter) ----

BUILTIN_COLUMN_ALIASES <- list(
  answer_timestamp = c(
    "answer timestamp", "answer date", "timestamp", "decision date",
    "tidsstempel", "svardato", "afgorelsesdato",
    "zaman damgasi", "yanit tarihi", "cevap tarihi", "karar tarihi"
  ),
  user_id = c(
    "userid", "user id", "user", "respondent id", "bruger id", "bruger",
    "kullanici id", "kullanici"
  ),
  permit_type = c(
    "permit type", "permit type permanent", "type", "tilladelsestype",
    "opholdstilladelse", "izin turu", "oturum izni turu"
  ),
  permit_subtype = c(
    "permit sub-type", "permit subtype", "sub-type", "subtype", "residence permit",
    "undertype", "opholdsgrundlag", "alt tur", "izin alt turu", "oturum turu"
  ),
  date_applied = c(
    "date applied", "application date", "applied", "ansogningsdato",
    "ansogt", "basvuru tarihi", "basvuru"
  ),
  decision = c("decision", "status", "afgorelse", "karar", "sonuc")
)

BUILTIN_PERMIT_TYPE_ALIASES <- list(
  permanent = c(
    "permanent", "permanent residence", "permanent residence permit", "pr",
    "permanent opholdstilladelse", "tidsubegraenset opholdstilladelse",
    "tidsubegraenset", "kalici", "kalici oturum", "kalici oturum izni"
  )
)

BUILTIN_SUBTYPE_ALIASES <- list(
  "1" = c("refugee", "flygtning", "multeci"),
  "51" = c("brexit"),
  "55" = c("study", "studie", "egitim", "ogrenci"),
  "56" = c("eu", "eea", "eu eea", "eu eos", "ab", "ab aea"),
  "57" = c("family", "family reunification", "familiesammenforing", "aile", "aile birlesimi"),
  "9" = c("work", "employment", "erhverv", "arbejde", "calisma", "is"),
  "120" = c("other", "ovrige", "andet", "diger")
)

BUILTIN_DECISION_ALIASES <- list(
  yes = c(
    "yes", "y", "approved", "granted", "accepted", "positive",
    "ja", "godkendt", "bevilget", "evet", "onaylandi", "olumlu", "kabul"
  ),
  no = c(
    "no", "n", "rejected", "refused", "denied", "negative",
    "nej", "afslag", "afvist", "hayir", "reddedildi", "olumsuz", "ret"
  ),
  waiting = c(
    "waiting", "waiting for decision", "pending", "in progress",
    "afventer", "afventer afgorelse", "venter", "venter pa afgorelse",
    "bekliyor", "karar bekleniyor", "beklemede", "karar bekliyorum"
  )
)

# Build lookup tables: normalised alias -> canonical code. Translated labels
# from every language column of the translation table are included, so a
# sheet exported with Turkish or Danish labels is understood automatically.
build_aliases <- function(translations) {
  lang_cols <- setdiff(names(translations), "key")
  labels_for <- function(key) {
    row <- translations[translations$key == key, lang_cols, drop = FALSE]
    unlist(row, use.names = FALSE)
  }
  make_map <- function(codes, builtin, key_prefix) {
    pairs <- lapply(codes, function(code) {
      a <- c(code, builtin[[code]], labels_for(paste0(key_prefix, code)))
      stats::setNames(rep(code, length(a)), normalize_key(a))
    })
    m <- unlist(pairs)
    m <- m[nzchar(names(m))]
    m[!duplicated(names(m))]
  }
  list(
    columns = make_map(SCHEMA_COLUMNS, BUILTIN_COLUMN_ALIASES, "col_"),
    permit_type = make_map(PERMIT_TYPES, BUILTIN_PERMIT_TYPE_ALIASES, "permit_type_"),
    permit_subtype = make_map(PERMIT_SUBTYPES$code, BUILTIN_SUBTYPE_ALIASES, "subtype_"),
    decision = make_map(DECISIONS, BUILTIN_DECISION_ALIASES, "decision_")
  )
}

lookup_code <- function(x, map) unname(map[normalize_key(strip_integer_float(x))])

# ---- Records: canonical character data frame ---------------------------------

empty_records <- function(n = 0) {
  cols <- lapply(SCHEMA_COLUMNS, function(i) rep(NA_character_, n))
  as.data.frame(stats::setNames(cols, SCHEMA_COLUMNS), stringsAsFactors = FALSE)
}

# Map arbitrary uploaded headers onto the canonical schema.
map_columns <- function(raw, aliases) {
  raw <- as.data.frame(raw, stringsAsFactors = FALSE, check.names = FALSE)
  canon <- unname(aliases$columns[normalize_key(names(raw))])
  canon[duplicated(canon) & !is.na(canon)] <- NA # first matching column wins
  out <- empty_records(nrow(raw))
  for (col in SCHEMA_COLUMNS) {
    j <- match(col, canon)
    if (!is.na(j)) {
      v <- as.character(raw[[j]])
      v[is_blank(v)] <- NA
      out[[col]] <- trimws(v)
    }
  }
  list(
    data = out,
    missing = setdiff(SCHEMA_COLUMNS, canon),
    ignored = names(raw)[is.na(canon)]
  )
}

# ---- Validation & derived fields --------------------------------------------
#
# Returns list(data, issues). `data` has one row per input row with parsed
# values, `valid` (no blocking error) and waiting-time fields:
#   end_date   decision date for decided rows; for waiting rows the answer
#              timestamp if given, otherwise `as_of` (usually today)
#   wait_days  end_date - date_applied
#   event      TRUE when decided (yes/no), FALSE when still waiting (censored)
clean_records <- function(records, aliases, day_first = TRUE, as_of = Sys.Date()) {
  n <- nrow(records)
  issues <- list()
  add_issue <- function(rows, column, problem, severity) {
    if (length(rows)) {
      issues[[length(issues) + 1]] <<- data.frame(
        row = rows, column = column, value = records[[column]][rows] %||% NA_character_,
        problem = problem, severity = severity, stringsAsFactors = FALSE
      )
    }
  }

  ts <- parse_datetime_flexible(records$answer_timestamp, day_first)
  applied <- parse_date_flexible(records$date_applied, day_first)
  ptype <- lookup_code(records$permit_type, aliases$permit_type)
  subtype <- lookup_code(records$permit_subtype, aliases$permit_subtype)
  decision <- lookup_code(records$decision, aliases$decision)
  user <- trimws(records$user_id)

  check <- function(col, parsed, bad_problem, severity = "error") {
    raw <- records[[col]]
    add_issue(which(is_blank(raw)), col, "issue_missing", severity)
    add_issue(which(!is_blank(raw) & is.na(parsed)), col, bad_problem, severity)
  }
  check("date_applied", applied, "issue_bad_date")
  check("permit_type", ptype, "issue_bad_value")
  check("decision", decision, "issue_bad_value")
  check("permit_subtype", subtype, "issue_bad_value", severity = "warning")

  missing_user <- which(is_blank(user))
  add_issue(missing_user, "user_id", "issue_missing_user", "warning")
  user[missing_user] <- paste0("row-", missing_user)

  decided <- decision %in% DECIDED
  answer_date <- as.Date(ts, tz = "UTC")
  ts_blank <- is_blank(records$answer_timestamp)
  add_issue(which(decided & ts_blank), "answer_timestamp", "issue_missing_decision_date", "error")
  add_issue(which(!ts_blank & is.na(ts)), "answer_timestamp", "issue_bad_date",
            "error")
  add_issue(which(!is.na(applied) & applied > as_of), "date_applied", "issue_future_date", "error")
  add_issue(which(!is.na(answer_date) & answer_date > as_of), "answer_timestamp", "issue_future_date", "error")
  add_issue(which(!is.na(applied) & !is.na(answer_date) & answer_date < applied),
            "answer_timestamp", "issue_decision_before_applied", "error")

  end_date <- rep(as.Date(as_of), n)
  has_ans <- !is.na(answer_date)
  end_date[has_ans] <- answer_date[has_ans]
  wait <- as.numeric(end_date - applied)

  issues_df <- if (length(issues)) do.call(rbind, issues) else data.frame(
    row = integer(), column = character(), value = character(),
    problem = character(), severity = character(), stringsAsFactors = FALSE
  )
  issues_df <- issues_df[order(issues_df$row, issues_df$severity), , drop = FALSE]
  rownames(issues_df) <- NULL
  error_rows <- unique(issues_df$row[issues_df$severity == "error"])

  data <- data.frame(
    row = seq_len(n),
    answer_timestamp = ts,
    user_id = user,
    permit_type = ptype,
    permit_subtype = ifelse(is.na(subtype), "unknown", subtype),
    date_applied = applied,
    decision = decision,
    end_date = end_date,
    wait_days = wait,
    event = decided,
    valid = !(seq_len(n) %in% error_rows),
    stringsAsFactors = FALSE
  )
  list(data = data, issues = issues_df)
}

# A respondent may answer several times (e.g. "waiting", later "yes").
# Keep one row per user and permit type: a decided answer beats a waiting one;
# otherwise the most recent answer (timestamp, then position in file) wins.
keep_latest_answer <- function(d) {
  if (!nrow(d)) return(d)
  ts <- as.numeric(d$answer_timestamp)
  ts[is.na(ts)] <- -Inf
  d <- d[order(d$event, ts, d$row, decreasing = TRUE), , drop = FALSE]
  d <- d[!duplicated(paste(d$user_id, d$permit_type, sep = "\r")), , drop = FALSE]
  d[order(d$row), , drop = FALSE]
}

# Example rows for the downloadable template.
template_records <- function() {
  data.frame(
    answer_timestamp = c("2026-10-28 09:15:00", "2026-11-03", ""),
    user_id = c("user-001", "user-002", "user-003"),
    permit_type = "permanent",
    permit_subtype = c("9", "57", "56"),
    date_applied = c("2025-12-15", "2025-11-20", "2026-04-02"),
    decision = c("yes", "no", "waiting"),
    stringsAsFactors = FALSE
  )
}
