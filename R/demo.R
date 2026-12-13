# Synthetic demo data in the canonical schema (character columns), so it goes
# through exactly the same cleaning as uploaded files. NOT real data.
# Processing times grow from ~4 to ~11 months over the period. Everybody
# answers the survey during the last six weeks (like a real survey campaign);
# some answered twice (first "waiting", later with a decision).
make_demo_data <- function(n = 220, seed = 2026, today = Sys.Date()) {
  if (exists(".Random.seed", envir = globalenv())) {
    old_seed <- get(".Random.seed", envir = globalenv())
    on.exit(assign(".Random.seed", old_seed, envir = globalenv()))
  }
  set.seed(seed)

  today <- as.Date(today)
  survey_start <- today - 42
  start <- today - 3 * 365
  span <- as.integer(survey_start - 14 - start)
  applied <- start + sort(sample.int(span, n, replace = TRUE))
  subtype <- sample(PERMIT_SUBTYPES$code, n, replace = TRUE,
                    prob = c(.08, .03, .04, .05, .12, .27, .36, .05))

  progress <- as.numeric(applied - start) / as.numeric(today - start)
  mean_wait <- 120 + 220 * progress
  mean_wait <- mean_wait * ifelse(subtype %in% c("1", "2"), 1.15, 1)
  wait <- round(stats::rgamma(n, shape = 7, rate = 7 / mean_wait))
  decided_on <- applied + wait

  responded_on <- survey_start + sample.int(42, n, replace = TRUE)
  decided <- decided_on <= responded_on
  decision <- ifelse(decided, ifelse(stats::runif(n) < .87, "yes", "no"), "waiting")

  clock <- function(k) sprintf("%02d:%02d:%02d", sample(8:21, k, TRUE), sample(0:59, k, TRUE), sample(0:59, k, TRUE))
  ids <- sprintf("demo-%04d", seq_len(n))
  main <- data.frame(
    responder_answer_date = paste(format(responded_on), clock(n)),
    authority_answer_date = ifelse(decided, format(decided_on), ""),
    user_id = ids, permit_type = "permanent", permit_subtype = subtype,
    date_applied = format(applied), decision = decision,
    stringsAsFactors = FALSE
  )

  # Earlier "waiting" answers from people whose decision came during the
  # survey: they answered once before the decision and once after.
  candidates <- which(decided & decided_on > survey_start + 1)
  again <- if (length(candidates) > 25) sample(candidates, 25) else candidates
  earlier <- main[again, ]
  first_answer <- survey_start + vapply(again, function(i) {
    sample.int(as.integer(decided_on[i] - survey_start) - 1, 1)
  }, 0L)
  earlier$responder_answer_date <- paste(format(first_answer), clock(length(again)))
  earlier$authority_answer_date <- ""
  earlier$decision <- "waiting"

  out <- rbind(earlier, main)
  rownames(out) <- NULL
  out[, SCHEMA_COLUMNS]
}
