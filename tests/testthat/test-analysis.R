make_d <- function(wait, event, decision = ifelse(event, "yes", "waiting"), subtype = "9") {
  data.frame(
    wait_days = wait, event = event, decision = decision, permit_subtype = subtype,
    date_applied = as.Date("2026-01-01") + seq_along(wait),
    end_date = as.Date("2026-01-01") + seq_along(wait) + wait,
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
})

test_that("monthly and subtype tables have expected shape", {
  d <- make_d(c(100, 200, 50, 80), c(TRUE, TRUE, FALSE, TRUE), subtype = c("9", "57", "9", "unknown"))
  st <- subtype_summary(d)
  expect_equal(st$permit_subtype, c("57", "9", "unknown"))
  am <- applications_by_month(d)
  expect_equal(sum(am$n), 4)
  dm <- decisions_by_month(d)
  expect_equal(sum(dm$n), 3)
  kc <- km_curve(d, "permit_subtype")
  expect_setequal(unique(kc$group), c("9", "57", "unknown"))
})
