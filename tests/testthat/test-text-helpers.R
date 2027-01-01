test_that("parse_email_date handles RFC 2822 dates and offsets", {
  x <- c(
    "Sun, 27 Dec 2026 17:34:19 +0000 (UTC)",
    "Mon, 4 Jan 2027 09:00:00 +0800",
    "4 Jan 2027 09:00 -0130",
    "not a date"
  )
  out <- Rbnb:::parse_email_date(x)
  expect_equal(format(out, "%Y-%m-%d %H:%M:%S", tz = "UTC"), c(
    "2026-12-27 17:34:19", "2027-01-04 01:00:00", "2027-01-04 10:30:00", NA
  ))
})

test_that("to_24h converts zh-TW 12-hour times", {
  loc <- airbnb_locale("zh-TW")
  conv <- function(p, h, m = "00") Rbnb:::to_24h(p, h, m, loc)
  expect_equal(conv("上午", "11"), "11:00")
  expect_equal(conv("上午", "12"), "00:00")
  expect_equal(conv("中午", "12"), "12:00")
  expect_equal(conv("下午", "4"), "16:00")
  expect_equal(conv("下午", "12"), "12:00")
  expect_equal(conv("晚上", "9", "30"), "21:30")
  expect_equal(conv("凌晨", "12"), "00:00")
  expect_equal(conv("凌晨", "1"), "01:00")
})

test_that("complete_date infers a missing year from the email date", {
  ref <- as.Date("2026-12-30")
  out <- Rbnb:::complete_date(c(NA, NA, 2026L), c(1L, 12L, 1L), c(2L, 31L, 2L), ref)
  expect_equal(out, as.Date(c("2027-01-02", "2026-12-31", "2026-01-02")))
})

test_that("extract_group returns the first non-missing capture group", {
  expect_equal(Rbnb:::extract_group(c("a1", "b2", "c"), "(?:a(\\d)|b(\\d))"), c("1", "2", NA))
  expect_equal(Rbnb:::extract_group("x 12 y", "\\d+"), "12")
})

test_that("squish_body removes invisible characters and extra spaces", {
  expect_equal(Rbnb:::squish_body("房⁠源 \n\n 到͏了­"), "房源 到了")
})

test_that("tidy_name title-cases all-caps Latin names only", {
  expect_equal(
    Rbnb:::tidy_name(c("TESTY-MCTEST", "Zzyx", "陳", NA)),
    c("Testy-Mctest", "Zzyx", "陳", NA)
  )
})
