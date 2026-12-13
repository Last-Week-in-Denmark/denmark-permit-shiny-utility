TODAY <- as.Date("2026-12-12")

rec <- function(...) {
  base <- list(responder_answer_date = "2026-12-01 10:00:00", authority_answer_date = "",
               user_id = "a", permit_type = "permanent", permit_subtype = "9",
               date_applied = "2026-01-01", decision = "waiting")
  args <- utils::modifyList(base, list(...))
  as.data.frame(args, stringsAsFactors = FALSE)[, SCHEMA_COLUMNS]
}

test_that("dates parse in ISO, day-first, month-first and Danish time formats", {
  x <- c("2026-12-05", "05/12/2026", "05.12.2026 14.03.22", "2026-12-05T14:03:22Z",
         "31/02/2026", "garbage", "", NA)
  got <- parse_datetime_flexible(x, day_first = TRUE)
  expect_equal(format(got[1:4], "%Y-%m-%d %H:%M:%S"),
               c("2026-12-05 00:00:00", "2026-12-05 00:00:00", "2026-12-05 14:03:22", "2026-12-05 14:03:22"))
  expect_true(all(is.na(got[5:8])))
  expect_equal(parse_date_flexible("12/05/2026", day_first = FALSE), as.Date("2026-12-05"))
})

test_that("spreadsheet serial dates, 1-digit day/month and '9.0' codes are understood", {
  got <- parse_datetime_flexible(c("45717.0", "46341.62097722222", "45717", "9.0", "123456"))
  expect_equal(format(got[1:3], "%Y-%m-%d %H:%M:%S"),
               c("2025-03-01 00:00:00", "2026-11-15 14:54:12", "2025-03-01 00:00:00"))
  expect_true(all(is.na(got[4:5])))
  expect_equal(format(parse_datetime_flexible(c("5/3/2026 9:05:01", "15/11/2026 14:54:12", "1/12/2025")),
                      "%Y-%m-%d %H:%M:%S"),
               c("2026-03-05 09:05:01", "2026-11-15 14:54:12", "2025-12-01 00:00:00"))
  r <- rec(responder_answer_date = "46341.62097722222", authority_answer_date = "46300",
           permit_subtype = "9.0", date_applied = "45717.0", decision = "yes")
  cl <- clean_records(r, ALIASES, today = TODAY)
  expect_true(cl$data$valid)
  expect_equal(cl$data$permit_subtype, "9")
  expect_equal(cl$data$wait_days, 583) # 2025-03-01 -> 2026-10-05
  expect_equal(nrow(cl$issues), 0)
})

test_that("waiting time uses the authorities' date, or the survey date while waiting", {
  r <- rbind(
    rec(user_id = "decided", decision = "yes", authority_answer_date = "2026-06-01"),
    rec(user_id = "waiting", responder_answer_date = "2026-11-01 08:00:00")
  )
  cl <- clean_records(r, ALIASES, today = TODAY)
  expect_true(all(cl$data$valid))
  expect_equal(cl$data$wait_days, c(151, 304))
  expect_equal(cl$data$event, c(TRUE, FALSE))
  # start = date_applied, event = authority_answer_date, censor = responder_answer_date
  expect_equal(cl$data$authority_answer_date, as.Date(c("2026-06-01", NA)))
  expect_equal(cl$data$censor_date, as.Date(c(NA, "2026-11-01")))
  expect_equal(cl$data$exit_date, as.Date(c("2026-06-01", "2026-11-01")))
})

test_that("headers and values are recognised in en/da/tr, incl. the legacy timestamp column", {
  raw <- data.frame(
    "Zaman damgası" = c("15/11/2026 14:54:12", "16/11/2026 9:01:00"),
    "Afgørelsesdato" = c("01/10/2026", ""),
    "Bruger-ID" = c("a", "b"),
    "İzin Türü" = c("Kalıcı oturum izni", "permanent"),
    "Undertype" = c("Erhverv", "57"),
    "Başvuru Tarihi" = c("1/1/2026", "2026-02-01"),
    "Afgørelse" = c("Evet", "afventer"),
    "Extra" = 1:2,
    check.names = FALSE
  )
  m <- map_columns(raw, ALIASES)
  expect_length(m$missing, 0)
  expect_equal(m$ignored, "Extra")
  cl <- clean_records(m$data, ALIASES, today = TODAY)
  expect_true(all(cl$data$valid))
  expect_equal(cl$data$permit_subtype, c("9", "57"))
  expect_equal(cl$data$decision, c("yes", "waiting"))
  expect_equal(cl$data$wait_days, c(273, 288))

  legacy <- map_columns(data.frame("Answer Timestamp" = "x", check.names = FALSE), ALIASES)
  expect_false("responder_answer_date" %in% legacy$missing)
  expect_true("authority_answer_date" %in% legacy$missing)
})

test_that("missing required columns are reported", {
  m <- map_columns(data.frame(decision = "yes"), ALIASES)
  expect_setequal(m$missing, setdiff(SCHEMA_COLUMNS, "decision"))
})

test_that("validation flags errors and warnings", {
  r <- rbind(
    rec(decision = "yes"),                                                  # 1 no decision date
    rec(decision = "yes", authority_answer_date = "2025-12-01"),            # 2 decided before applied
    rec(decision = "no", authority_answer_date = "2026-05-01", permit_subtype = "foo"), # 3 warning
    rec(user_id = NA),                                                      # 4 warning
    rec(date_applied = "2027-01-01", decision = "maybe"),                   # 5 future + bad value
    rec(responder_answer_date = ""),                                        # 6 waiting w/o survey date
    rec(authority_answer_date = "2026-05-01"),                              # 7 waiting with decision date
    rec(decision = "yes", authority_answer_date = "2026-12-05"),            # 8 decision after survey
    rec(responder_answer_date = "2025-12-01")                               # 9 survey before applied
  )
  cl <- clean_records(r, ALIASES, today = TODAY)
  expect_equal(cl$data$valid, c(FALSE, FALSE, TRUE, TRUE, FALSE, FALSE, TRUE, TRUE, FALSE))
  iss <- cl$issues
  p <- function(i) iss$problem[iss$row == i]
  expect_true("issue_missing_decision_date" %in% p(1))
  expect_true("issue_decision_before_applied" %in% p(2))
  expect_equal(iss$severity[iss$row == 3], "warning")
  expect_equal(cl$data$permit_subtype[3], "unknown")
  expect_equal(cl$data$user_id[4], "row-4")
  expect_true(all(c("issue_future_date", "issue_bad_value") %in% p(5)))
  expect_true("issue_missing_responder_date" %in% p(6))
  expect_equal(p(7), "issue_waiting_with_decision_date")
  expect_true(is.na(cl$data$authority_answer_date[7]))
  expect_equal(p(8), "issue_decision_after_response")
  expect_true("issue_response_before_applied" %in% p(9))
  expect_equal(issue_counts(iss), list(error_rows = 5L, warnings = 4L))
})

test_that("latest / decided answer per user is kept", {
  r <- rbind(
    rec(user_id = "a", responder_answer_date = "2026-11-01 10:00:00"),
    rec(user_id = "a", responder_answer_date = "2026-12-01 10:00:00",
        decision = "yes", authority_answer_date = "2026-11-20"),
    rec(user_id = "b", responder_answer_date = "2026-11-01 10:00:00"),
    rec(user_id = "b", responder_answer_date = "2026-12-01 10:00:00")
  )
  d <- keep_latest_answer(clean_records(r, ALIASES, today = TODAY)$data)
  expect_equal(d$user_id, c("a", "b"))
  expect_equal(d$decision, c("yes", "waiting"))
  expect_equal(d$wait_days, c(323, 334))
})

test_that("template and demo data round-trip through CSV and validate", {
  tmp <- tempfile(fileext = ".csv")
  write_csv_utf8(template_records(), tmp)
  m <- map_columns(read_permit_file(tmp), ALIASES)
  expect_length(m$missing, 0)
  cl <- clean_records(m$data, ALIASES, today = TODAY)
  expect_true(all(cl$data$valid))
  expect_equal(nrow(cl$issues), 0)

  demo <- make_demo_data(today = TODAY)
  cl <- clean_records(demo, ALIASES, today = TODAY)
  expect_true(all(cl$data$valid))
  expect_equal(nrow(cl$issues), 0)
  expect_true(any(!cl$data$event) && any(cl$data$event))
})

test_that("semicolon CSV (Danish Excel) is read", {
  tmp <- tempfile(fileext = ".csv")
  writeLines(c("Tidsstempel;Afgørelsesdato;UserId;Permit Type;Permit Sub-Type;Date Applied;Decision",
               "20.11.2026 10.00.00;03.11.2026;x;Permanent;Familiesammenføring;20.11.2025;Ja"),
             tmp, useBytes = TRUE)
  m <- map_columns(read_permit_file(tmp), ALIASES)
  expect_length(m$missing, 0)
  cl <- clean_records(m$data, ALIASES, today = TODAY)
  expect_true(cl$data$valid)
  expect_equal(cl$data$permit_subtype, "57")
  expect_equal(cl$data$wait_days, 348)
})

test_that("Excel files with real date cells are read as dates", {
  skip_if_not_installed("writexl")
  tmp <- tempfile(fileext = ".xlsx")
  writexl::write_xlsx(data.frame(
    "Answer Timestamp" = as.POSIXct(c("2026-11-15 14:54:12", "2026-11-16 08:00:00"), tz = "UTC"),
    "Authority Answer Date" = as.Date(c("2026-10-05", NA)),
    "UserId" = c("a", "b"), "Permit Type" = "Permanent", "Permit Sub-Type" = c(9, 57),
    "Date Applied" = as.Date(c("2025-03-01", "2026-01-05")), "Decision" = c("yes", "waiting"),
    check.names = FALSE), tmp)
  raw <- read_permit_file(tmp)
  expect_equal(raw[["Permit Sub-Type"]], c("9", "57"))
  cl <- clean_records(map_columns(raw, ALIASES)$data, ALIASES, today = TODAY)
  expect_true(all(cl$data$valid))
  expect_equal(cl$data$wait_days, c(583, 315))
})

test_that("every language has every key filled", {
  for (l in LANGUAGES) {
    expect_true(all(nzchar(TRANSLATIONS[[l]])), info = l)
  }
  t <- make_translator(TRANSLATIONS, "tr")
  expect_equal(t("msg_loaded", n = 3, file = "a.csv"), "a.csv dosyasından 3 satır yüklendi.")
  expect_equal(fmt_pct(0.5, t), "%50")
  for (col in SCHEMA_COLUMNS) {
    for (prefix in c("col_", "fmt_", "desc_")) {
      expect_true(paste0(prefix, col) %in% TRANSLATIONS$key, info = paste0(prefix, col))
    }
  }
})
