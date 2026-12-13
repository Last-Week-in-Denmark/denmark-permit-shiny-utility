# Waiting-time analysis.
#
# Applications still waiting are right-censored: we only know they have
# waited *at least* wait_days. Taking the median of decided cases only would
# under-estimate queue times (recent applicants appear only if they were
# fast). We therefore use the Kaplan-Meier estimator for the share of
# applications still waiting after t days and its median.

WAIT_UNITS <- c(days = 1, weeks = 7, months = 365.25 / 12)

km_fit <- function(d) {
  survival::survfit(survival::Surv(wait_days, event) ~ 1, data = d)
}

km_median <- function(d) {
  if (!nrow(d) || !any(d$event)) return(NA_real_)
  unname(summary(km_fit(d))$table["median"])
}

# Step-curve data (time, surv) for plotting, optionally per group column.
km_curve <- function(d, group = NULL) {
  empty <- data.frame(time = numeric(), surv = numeric(), group = character())
  if (!nrow(d)) return(empty)
  g <- if (is.null(group)) rep("all", nrow(d)) else as.character(d[[group]])
  pieces <- lapply(split(d, g), function(s) {
    fit <- km_fit(s)
    data.frame(time = c(0, fit$time), surv = c(1, fit$surv))
  })
  out <- do.call(rbind, Map(function(p, nm) {
    p$group <- nm
    p
  }, pieces, names(pieces)))
  rownames(out) <- NULL
  out
}

summary_stats <- function(d) {
  decided <- d$wait_days[d$event]
  waiting <- d$wait_days[!d$event]
  list(
    n = nrow(d),
    n_decided = length(decided),
    n_yes = sum(d$decision == "yes"),
    n_no = sum(d$decision == "no"),
    n_waiting = length(waiting),
    approval_rate = if (length(decided)) mean(d$decision[d$event] == "yes") else NA_real_,
    km_median = km_median(d),
    median_decided = if (length(decided)) stats::median(decided) else NA_real_,
    longest_waiting = if (length(waiting)) max(waiting) else NA_real_
  )
}

subtype_summary <- function(d) {
  cols <- c("permit_subtype", "n", "n_decided", "n_waiting", "approval_rate",
            "p25", "median_decided", "p75", "km_median", "longest_waiting")
  if (!nrow(d)) {
    out <- as.data.frame(stats::setNames(replicate(length(cols), numeric(), simplify = FALSE), cols))
    out$permit_subtype <- character()
    return(out)
  }
  rows <- lapply(split(d, d$permit_subtype), function(s) {
    dec <- s$wait_days[s$event]
    q <- if (length(dec)) stats::quantile(dec, c(.25, .5, .75), names = FALSE) else rep(NA_real_, 3)
    data.frame(
      permit_subtype = s$permit_subtype[1],
      n = nrow(s),
      n_decided = length(dec),
      n_waiting = sum(!s$event),
      approval_rate = if (length(dec)) mean(s$decision[s$event] == "yes") else NA_real_,
      p25 = q[1], median_decided = q[2], p75 = q[3],
      km_median = km_median(s),
      longest_waiting = if (any(!s$event)) max(s$wait_days[!s$event]) else NA_real_,
      stringsAsFactors = FALSE
    )
  })
  out <- do.call(rbind, rows)
  out <- out[order(match(out$permit_subtype, c(PERMIT_SUBTYPES$code, "unknown"))), , drop = FALSE]
  rownames(out) <- NULL
  out
}

# Count of applications per application month and current status.
applications_by_month <- function(d) {
  if (!nrow(d)) return(data.frame(month = as.Date(character()), decision = character(), n = integer()))
  out <- as.data.frame(
    table(month = format(month_start(d$date_applied)), decision = factor(d$decision, levels = DECISIONS)),
    stringsAsFactors = FALSE
  )
  names(out)[names(out) == "Freq"] <- "n"
  out$month <- as.Date(out$month)
  out
}

# For decisions received in each calendar month (grouped by the event date,
# authority_answer_date): how long had those people waited? NAIVE: only
# decided cases are included, so months where long-waiting people are still
# in the queue look faster than they are.
decisions_by_month <- function(d) {
  dec <- d[d$event, , drop = FALSE]
  if (!nrow(dec)) {
    return(data.frame(month = as.Date(character()), n = integer(), median = numeric(),
                      p25 = numeric(), p75 = numeric()))
  }
  groups <- split(dec$wait_days, format(month_start(dec$authority_answer_date)))
  out <- data.frame(
    month = as.Date(names(groups)),
    n = vapply(groups, length, 0L),
    median = vapply(groups, stats::median, 0),
    p25 = vapply(groups, stats::quantile, 0, probs = .25, names = FALSE),
    p75 = vapply(groups, stats::quantile, 0, probs = .75, names = FALSE)
  )
  rownames(out) <- NULL
  out[order(out$month), , drop = FALSE]
}

# ---- Application cohorts ----------------------------------------------------
#
# Start dates differ and the queue may be overloaded or relaxed at different
# times, so pooling everybody (as the overall Kaplan-Meier curve does) is
# naive. Grouping by when people applied and estimating each group separately
# shows whether waits changed. Recent cohorts have short follow-up: their
# median may not be reached yet.

COHORT_MONTHS <- c(3L, 6L, 12L)

# Label like "2025-01 - 2025-06" for the period containing each date.
application_cohort <- function(dates, months = 6L) {
  y <- as.integer(format(dates, "%Y"))
  m <- as.integer(format(dates, "%m"))
  first <- ((m - 1L) %/% months) * months + 1L
  last <- first + months - 1L
  out <- sprintf("%04d-%02d \u2013 %04d-%02d", y, first, y, last)
  out[is.na(dates)] <- NA_character_
  out
}

# Share decided within t days (1 - KM survival). NA when the answer would be
# an extrapolation: nobody was followed for t days and some were still
# waiting at the end of their follow-up. (If everybody already has a
# decision before t, the share is known to be 100%.)
km_decided_by <- function(d, t) {
  if (!nrow(d)) return(NA_real_)
  fit <- km_fit(d)
  if (t > max(d$wait_days) && utils::tail(fit$surv, 1) > 0) return(NA_real_)
  1 - summary(fit, times = t, extend = TRUE)$surv
}

cohort_summary <- function(d, months = 6L) {
  cols <- c("cohort", "n", "n_decided", "n_waiting", "km_median", "decided_6m", "decided_12m", "max_followup")
  if (!nrow(d)) {
    out <- as.data.frame(stats::setNames(replicate(length(cols), numeric(), simplify = FALSE), cols))
    out$cohort <- character()
    return(out)
  }
  d$cohort <- application_cohort(d$date_applied, months)
  rows <- lapply(split(d, d$cohort), function(s) {
    data.frame(
      cohort = s$cohort[1], n = nrow(s), n_decided = sum(s$event), n_waiting = sum(!s$event),
      km_median = km_median(s),
      decided_6m = km_decided_by(s, 6 * WAIT_UNITS[["months"]]),
      decided_12m = km_decided_by(s, 12 * WAIT_UNITS[["months"]]),
      max_followup = max(s$wait_days),
      stringsAsFactors = FALSE
    )
  })
  out <- do.call(rbind, rows)
  out <- out[order(out$cohort), , drop = FALSE]
  rownames(out) <- NULL
  out
}
