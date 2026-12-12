test_that("dates parse in ISO, day-first, month-first and Danish time formats", {
  x <- c("2026-12-05", "05/12/2026", "05.12.2026 14.03.22", "2026-12-05T14:03:22Z",
         "31/02/2026", "garbage", "", NA)
  got <- parse_datetime_flexible(x, day_first = TRUE)
  expect_equal(format(got[1:4], "%Y-%m-%d %H:%M:%S"),
               c("2026-12-05 00:00:00", "2026-12-05 00:00:00", "2026-12-05 14:03:22", "2026-12-05 14:03:22"))
  expect_true(all(is.na(got[5:8])))
  expect_equal(parse_date_flexible("12/05/2026", day_first = FALSE), as.Date("2026-12-05"))
})

test_that("headers and values are recognised in en/da/tr", {
  raw <- data.frame(
    "Zaman damgası" = c("2026-10-01", ""),
    "Bruger-ID" = c("a", "b"),
    "İzin Türü" = c("Kalıcı oturum izni", "permanent"),
    "Undertype" = c("Erhverv", "57"),
    "Başvuru Tarihi" = c("01/01/2026", "2026-02-01"),
    "Afgørelse" = c("Evet", "afventer"),
    "Extra" = 1:2,
    check.names = FALSE
  )
  m <- map_columns(raw, ALIASES)
  expect_length(m$missing, 0)
  expect_equal(m$ignored, "Extra")
  cl <- clean_records(m$data, ALIASES, as_of = as.Date("2026-12-01"))
  expect_true(all(cl$data$valid))
  expect_equal(cl$data$permit_type, c("permanent", "permanent"))
  expect_equal(cl$data$permit_subtype, c("9", "57"))
  expect_equal(cl$data$decision, c("yes", "waiting"))
  expect_equal(cl$data$wait_days, c(273, 303))
  expect_equal(cl$data$event, c(TRUE, FALSE))
})

test_that("missing required columns are reported", {
  m <- map_columns(data.frame(decision = "yes"), ALIASES)
  expect_setequal(m$missing, setdiff(SCHEMA_COLUMNS, "decision"))
})

test_that("validation flags errors and warnings", {
  rec <- data.frame(
    answer_timestamp = c(NA, "2026-01-01", "2026-05-01", NA, "2026-05-01"),
    user_id = c("a", "b", "c", NA, "e"),
    permit_type = "permanent",
    permit_subtype = c("9", "9", "foo", "9", "9"),
    date_applied = c("2026-01-01", "2026-03-01", "2026-01-01", "2026-01-01", "2027-01-01"),
    decision = c("yes", "yes", "no", "waiting", "maybe"),
    stringsAsFactors = FALSE
  )
  cl <- clean_records(rec, ALIASES, as_of = as.Date("2026-06-01"))
  expect_equal(cl$data$valid, c(FALSE, FALSE, TRUE, TRUE, FALSE))
  iss <- cl$issues
  expect_true("issue_missing_decision_date" %in% iss$problem[iss$row == 1])
  expect_true("issue_decision_before_applied" %in% iss$problem[iss$row == 2])
  expect_equal(iss$severity[iss$row == 3], "warning")
  expect_equal(cl$data$permit_subtype[3], "unknown")
  expect_equal(cl$data$user_id[4], "row-4")
  expect_true(all(c("issue_future_date", "issue_bad_value") %in% iss$problem[iss$row == 5]))
})

test_that("latest / decided answer per user is kept", {
  rec <- data.frame(
    answer_timestamp = c(NA, "2026-05-01", NA),
    user_id = c("a", "a", "b"),
    permit_type = "permanent", permit_subtype = "9",
    date_applied = "2026-01-01",
    decision = c("waiting", "yes", "waiting"),
    stringsAsFactors = FALSE
  )
  d <- keep_latest_answer(clean_records(rec, ALIASES, as_of = as.Date("2026-06-01"))$data)
  expect_equal(d$user_id, c("a", "b"))
  expect_equal(d$decision, c("yes", "waiting"))
})

test_that("template and demo data round-trip through CSV and validate", {
  tmp <- tempfile(fileext = ".csv")
  write_csv_utf8(template_records(), tmp)
  m <- map_columns(read_permit_file(tmp), ALIASES)
  expect_length(m$missing, 0)
  cl <- clean_records(m$data, ALIASES, as_of = as.Date("2026-12-12"))
  expect_true(all(cl$data$valid))

  demo <- make_demo_data(as_of = as.Date("2026-12-12"))
  cl <- clean_records(demo, ALIASES, as_of = as.Date("2026-12-12"))
  expect_true(all(cl$data$valid))
  expect_equal(nrow(cl$issues), 0)
})

test_that("semicolon CSV (Danish Excel) is read", {
  tmp <- tempfile(fileext = ".csv")
  writeLines(c("Answer Timestamp;UserId;Permit Type;Permit Sub-Type;Date Applied;Decision",
               "03.11.2026 10.00.00;x;Permanent;Familiesammenføring;20.11.2025;Ja"),
             tmp, useBytes = TRUE)
  m <- map_columns(read_permit_file(tmp), ALIASES)
  expect_length(m$missing, 0)
  cl <- clean_records(m$data, ALIASES, as_of = as.Date("2026-12-12"))
  expect_true(cl$data$valid)
  expect_equal(cl$data$permit_subtype, "57")
})

test_that("every language has every key filled", {
  for (l in LANGUAGES) {
    expect_true(all(nzchar(TRANSLATIONS[[l]])), info = l)
  }
  t <- make_translator(TRANSLATIONS, "tr")
  expect_equal(t("msg_loaded", n = 3, file = "a.csv"), "a.csv dosyasından 3 satır yüklendi.")
  expect_equal(fmt_pct(0.5, t), "%50")
})
