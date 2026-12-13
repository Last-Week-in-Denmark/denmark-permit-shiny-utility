# Data schema: canonical columns, permit codes, aliases, validation and
# derived waiting-time fields. Keep ASCII-only; human-readable labels live in
# i18n/translations.csv (keys col_*, permit_type_*, subtype_*, decision_*).

# ---- Canonical schema -------------------------------------------------------
#
# responder_answer_date  When the respondent filled in the survey (e.g. the
#                        Google Forms timestamp). Required. For people still
#                        waiting it is the last day we know they were waiting.
# authority_answer_date  When the Danish authorities' decision was received.
#                        Required when decision is yes/no; blank while waiting.
# user_id                Pseudonymous respondent id (used to keep latest answer).
# permit_type            Currently only "permanent".
# permit_subtype         Statistics Denmark VAN66P "OPHOLD" code (or its label).
# date_applied           Date the application was submitted.
# decision               yes / no / waiting

SCHEMA_COLUMNS <- c(
  "responder_answer_date", "authority_answer_date", "user_id", "permit_type",
  "permit_subtype", "date_applied", "decision"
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
  responder_answer_date = c(
    "responder answer date", "survey answer date", "survey date", "response date",
    "answered at", "timestamp", "answer timestamp", "answer_timestamp",
    "tidsstempel", "svartidspunkt", "besvarelsesdato", "besvaret",
    "zaman damgasi", "yanit zamani", "anket tarihi", "anketi doldurma tarihi"
  ),
  authority_answer_date = c(
    "authority answer date", "decision date", "date of decision", "decision received",
    "afgorelsesdato", "dato for afgorelse", "afgorelse modtaget",
    "karar tarihi", "kararin geldigi tarih", "kurum yanit tarihi", "resmi yanit tarihi"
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
# values, `valid` (no blocking error) and survival-analysis fields:
#   date_applied           start of observation (differs per person)
#   authority_answer_date  event date; only set for decided rows (yes/no)
#   censor_date            responder_answer_date for people still waiting:
#                          the last day we know they had no decision
#   exit_date              event date if decided, otherwise censor date
#   wait_days              exit_date - date_applied
#   event                  TRUE when decided, FALSE when censored
# `today` is only used to reject dates in the future.
clean_records <- function(records, aliases, day_first = TRUE, today = Sys.Date()) {
  n <- nrow(records)
  today <- as.Date(today)
  issues <- list()
  add_issue <- function(rows, column, problem, severity) {
    if (length(rows)) {
      issues[[length(issues) + 1]] <<- data.frame(
        row = rows, column = column, value = records[[column]][rows] %||% NA_character_,
        problem = problem, severity = severity, stringsAsFactors = FALSE
      )
    }
  }

  responded <- parse_datetime_flexible(records$responder_answer_date, day_first)
  decided_at <- parse_datetime_flexible(records$authority_answer_date, day_first)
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
  waiting <- decision %in% "waiting"
  resp_date <- as.Date(responded, tz = "UTC")
  dec_date <- as.Date(decided_at, tz = "UTC")
  resp_blank <- is_blank(records$responder_answer_date)
  dec_blank <- is_blank(records$authority_answer_date)

  # Survey answer date: needed to know how long people have been waiting.
  add_issue(which(!resp_blank & is.na(responded)), "responder_answer_date", "issue_bad_date", "error")
  add_issue(which(resp_blank & waiting), "responder_answer_date", "issue_missing_responder_date", "error")
  add_issue(which(resp_blank & !waiting), "responder_answer_date", "issue_missing", "warning")
  add_issue(which(!is.na(resp_date) & resp_date > today), "responder_answer_date", "issue_future_date", "error")
  add_issue(which(!is.na(applied) & !is.na(resp_date) & resp_date < applied),
            "responder_answer_date", "issue_response_before_applied", "error")

  # Authorities' decision date: needed for yes/no, meaningless while waiting.
  add_issue(which(decided & dec_blank), "authority_answer_date", "issue_missing_decision_date", "error")
  add_issue(which(decided & !dec_blank & is.na(decided_at)), "authority_answer_date", "issue_bad_date", "error")
  add_issue(which(waiting & !dec_blank), "authority_answer_date", "issue_waiting_with_decision_date", "warning")
  add_issue(which(decided & !is.na(dec_date) & dec_date > today), "authority_answer_date", "issue_future_date", "error")
  add_issue(which(decided & !is.na(applied) & !is.na(dec_date) & dec_date < applied),
            "authority_answer_date", "issue_decision_before_applied", "error")
  add_issue(which(decided & !is.na(dec_date) & !is.na(resp_date) & dec_date > resp_date),
            "authority_answer_date", "issue_decision_after_response", "warning")

  add_issue(which(!is.na(applied) & applied > today), "date_applied", "issue_future_date", "error")

  dec_date[!decided] <- NA
  censor_date <- resp_date
  censor_date[decided] <- NA
  exit_date <- as.Date(ifelse(decided, dec_date, censor_date), origin = "1970-01-01")
  wait <- as.numeric(exit_date - applied)

  issues_df <- if (length(issues)) do.call(rbind, issues) else data.frame(
    row = integer(), column = character(), value = character(),
    problem = character(), severity = character(), stringsAsFactors = FALSE
  )
  issues_df <- issues_df[order(issues_df$row, issues_df$severity), , drop = FALSE]
  rownames(issues_df) <- NULL
  error_rows <- unique(issues_df$row[issues_df$severity == "error"])

  data <- data.frame(
    row = seq_len(n),
    responder_answer_date = responded,
    authority_answer_date = dec_date,
    user_id = user,
    permit_type = ptype,
    permit_subtype = ifelse(is.na(subtype), "unknown", subtype),
    date_applied = applied,
    decision = decision,
    censor_date = censor_date,
    exit_date = exit_date,
    wait_days = wait,
    event = decided,
    valid = !(seq_len(n) %in% error_rows),
    stringsAsFactors = FALSE
  )
  list(data = data, issues = issues_df)
}

# Count rows with errors / warnings, e.g. to tell the user after an upload.
issue_counts <- function(issues) {
  list(
    error_rows = length(unique(issues$row[issues$severity == "error"])),
    warnings = sum(issues$severity == "warning")
  )
}

# A respondent may answer several times (e.g. "waiting", later "yes").
# Keep one row per user and permit type: a decided answer beats a waiting one;
# otherwise the most recent survey answer (then position in file) wins.
keep_latest_answer <- function(d) {
  if (!nrow(d)) return(d)
  ts <- as.numeric(d$responder_answer_date)
  ts[is.na(ts)] <- -Inf
  d <- d[order(d$event, ts, d$row, decreasing = TRUE), , drop = FALSE]
  d <- d[!duplicated(paste(d$user_id, d$permit_type, sep = "\r")), , drop = FALSE]
  d[order(d$row), , drop = FALSE]
}

# Example rows for the downloadable template.
template_records <- function() {
  data.frame(
    responder_answer_date = c("2026-11-20 09:15:00", "2026-11-21 18:02:41", "2026-11-25 12:30:00"),
    authority_answer_date = c("2026-10-28", "2026-11-03", ""),
    user_id = c("user-001", "user-002", "user-003"),
    permit_type = "permanent",
    permit_subtype = c("9", "57", "56"),
    date_applied = c("2025-12-15", "2025-11-20", "2026-04-02"),
    decision = c("yes", "no", "waiting"),
    stringsAsFactors = FALSE
  )
}
