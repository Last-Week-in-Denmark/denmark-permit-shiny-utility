make_d <- function(wait, event, decision = ifelse(event, "yes", "waiting"), subtype = "9",
                   applied = as.Date("2026-01-01") + seq_along(wait)) {
  exit <- applied + wait
  data.frame(
    wait_days = wait, event = event, decision = decision, permit_subtype = subtype,
    date_applied = applied,
    authority_answer_date = as.Date(ifelse(event, exit, NA), origin = "1970-01-01"),
    censor_date = as.Date(ifelse(event, NA, exit), origin = "1970-01-01"),
    exit_date = exit,
    stringsAsFactors = FALSE
  )
}

test_that("KM median accounts for censored waits", {
  d <- make_d(c(100, 200, 300, 400), c(TRUE, TRUE, TRUE, TRUE))
  expect_equal(km_median(d), 250)
  # Two long-waiting people still pending: median must be higher than naive.
  d2 <- make_d(c(100, 200, 350, 350), c(TRUE, TRUE, FALSE, FALSE))
  expect_true(is.na(km_median(d2)) || km_median(d2) > 150)
  expect_true(is.na(km_median(make_d(10, FALSE))))
})

test_that("summaries work, including empty input", {
  d <- make_d(c(100, 200, 50), c(TRUE, TRUE, FALSE), decision = c("yes", "no", "waiting"))
  s <- summary_stats(d)
  expect_equal(s$n, 3)
  expect_equal(s$approval_rate, 0.5)
  expect_equal(s$longest_waiting, 50)
  e <- summary_stats(d[0, ])
  expect_equal(e$n, 0)
  expect_true(is.na(e$km_median))
  expect_equal(nrow(subtype_summary(d[0, ])), 0)
  expect_equal(nrow(km_curve(d[0, ])), 0)
  expect_equal(nrow(decisions_by_month(d[0, ])), 0)
  expect_equal(nrow(applications_by_month(d[0, ])), 0)
  expect_equal(nrow(cohort_summary(d[0, ])), 0)
})

test_that("monthly and subtype tables have expected shape", {
  d <- make_d(c(100, 200, 50, 80), c(TRUE, TRUE, FALSE, TRUE), subtype = c("9", "57", "9", "unknown"))
  st <- subtype_summary(d)
  expect_equal(st$permit_subtype, c("57", "9", "unknown"))
  am <- applications_by_month(d)
  expect_equal(sum(am$n), 4)
  kc <- km_curve(d, "permit_subtype")
  expect_setequal(unique(kc$group), c("9", "57", "unknown"))
})

test_that("views use the right date: applications by start, decisions by event date", {
  d <- make_d(c(40, 70, 30), c(TRUE, TRUE, FALSE),
              applied = as.Date(c("2026-01-10", "2026-02-10", "2026-02-20")))
  am <- applications_by_month(d)
  expect_equal(am$n[am$month == as.Date("2026-01-01") & am$decision == "yes"], 1)
  expect_equal(sum(am$n[am$month == as.Date("2026-02-01")]), 2)
  dm <- decisions_by_month(d) # events on 2026-02-19 and 2026-04-21; censored row excluded
  expect_equal(dm$month, as.Date(c("2026-02-01", "2026-04-01")))
  expect_equal(dm$median, c(40, 70))
})

test_that("application cohorts are estimated separately", {
  expect_equal(application_cohort(as.Date(c("2025-02-03", "2025-08-01", NA)), 6L),
               c("2025-01 \u2013 2025-06", "2025-07 \u2013 2025-12", NA))
  expect_equal(application_cohort(as.Date("2025-05-01"), 3L), "2025-04 \u2013 2025-06")
  # Early cohort: fast queue. Late cohort: slow queue with people still waiting.
  early <- make_d(c(100, 120, 140), TRUE, applied = as.Date(c("2025-01-10", "2025-02-10", "2025-03-10")))
  late <- make_d(c(300, 330, 340), c(TRUE, TRUE, FALSE),
                 applied = as.Date(c("2025-07-10", "2025-08-10", "2025-09-10")))
  cs <- cohort_summary(rbind(early, late), 6L)
  expect_equal(cs$n, c(3, 3))
  expect_equal(cs$km_median, c(120, 330))
  expect_equal(cs$decided_6m, c(1, 0))    # early: everybody decided by 140 days
  expect_equal(cs$decided_12m[1], 1)
  expect_true(is.na(cs$decided_12m[2]))   # late: still waiting at 340 days, nobody followed 12 months
  # Exactly half still waiting at an event time: median is the midpoint to the next event.
  expect_equal(km_median(make_d(c(300, 330, 200), c(TRUE, TRUE, FALSE))), 315)
})
