# Synthetic demo data in the canonical schema (character columns), so it goes
# through exactly the same cleaning as uploaded files. NOT real data.
# Processing times grow from ~4 to ~11 months over the period, and some
# respondents answered twice (first "waiting", later a decision).
make_demo_data <- function(n = 220, seed = 2026, as_of = Sys.Date()) {
  if (exists(".Random.seed", envir = globalenv())) {
    old_seed <- get(".Random.seed", envir = globalenv())
    on.exit(assign(".Random.seed", old_seed, envir = globalenv()))
  }
  set.seed(seed)

  as_of <- as.Date(as_of)
  start <- as_of - 3 * 365
  span <- as.integer(as_of - 30 - start)
  applied <- start + sort(sample.int(span, n, replace = TRUE))
  subtype <- sample(PERMIT_SUBTYPES$code, n, replace = TRUE,
                    prob = c(.08, .03, .04, .05, .12, .27, .36, .05))

  progress <- as.numeric(applied - start) / as.numeric(as_of - start)
  mean_wait <- 120 + 220 * progress
  mean_wait <- mean_wait * ifelse(subtype %in% c("1", "2"), 1.15, 1)
  wait <- round(stats::rgamma(n, shape = 7, rate = 7 / mean_wait))
  decided_on <- applied + wait
  decided <- decided_on <= as_of
  decision <- ifelse(decided, ifelse(stats::runif(n) < .87, "yes", "no"), "waiting")

  clock <- function(k) sprintf("%02d:%02d:%02d", sample(8:21, k, TRUE), sample(0:59, k, TRUE), sample(0:59, k, TRUE))
  answer <- ifelse(decided, paste(format(decided_on), clock(n)), "")

  ids <- sprintf("demo-%04d", seq_len(n))
  main <- data.frame(
    answer_timestamp = answer, user_id = ids, permit_type = "permanent",
    permit_subtype = subtype, date_applied = format(applied), decision = decision,
    stringsAsFactors = FALSE
  )

  # Earlier "waiting" answers from 25 people who later got a decision.
  again <- sample(which(decided), min(25, sum(decided)))
  earlier <- main[again, ]
  earlier$answer_timestamp <- ""
  earlier$decision <- "waiting"

  out <- rbind(earlier, main)
  rownames(out) <- NULL
  out[, SCHEMA_COLUMNS]
}
