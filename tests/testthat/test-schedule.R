# A small reservations table: two units, back-to-back and spaced-out stays.
sched_res <- function() {
  tibble::tibble(
    confirmation_code = c("HM01", "HM02", "HM03", "HM04", "HM05", "HM06"),
    status = c("confirmed", "confirmed", "confirmed", "confirmed", "confirmed", "cancelled"),
    unit = c("1A", "1A", "1A", "2B", "2B", "2B"),
    guest_first_name = c("Ann", "Ben", "Cat", "Dan", "Eve", "Fox"),
    guests = c(2L, 3L, 1L, 4L, 2L, 2L),
    checkin_date = as.Date(c("2027-03-01", "2027-03-05", "2027-03-20",
                             "2027-03-02", "2027-03-07", "2027-03-05")),
    checkout_date = as.Date(c("2027-03-05", "2027-03-08", "2027-03-22",
                              "2027-03-05", "2027-03-09", "2027-03-06")),
    checkin_time = c("16:00", "15:00", "16:00", "16:00", "18:00", "16:00"),
    checkout_time = "11:00",
    booked_at = as.POSIXct(c("2027-02-01 09:00", "2027-03-05 02:00", "2027-02-01 09:00",
                             "2027-02-01 09:00", "2027-03-07 03:00", "2027-03-05 01:00"),
                           tz = "UTC")
  )
}

test_that("keycard_drops chooses checkout day or the day before", {
  drops <- keycard_drops(sched_res())
  row <- function(code) drops[drops$confirmation_code == code, ]
  # First stay in a unit: day before.
  expect_equal(row("HM01")$drop_date, as.Date("2027-02-28"))
  expect_equal(row("HM01")$timing, "day_before")
  # Same-day turnover: at the previous checkout.
  expect_equal(row("HM02")$drop_date, as.Date("2027-03-05"))
  expect_equal(row("HM02")$timing, "at_checkout")
  # 12-day gap: day before.
  expect_equal(row("HM03")$drop_date, as.Date("2027-03-19"))
  # 2-day gap (within lead_days): at checkout. Both 03-05 checkouts count.
  expect_equal(row("HM05")$drop_date, as.Date("2027-03-05"))
  expect_equal(row("HM05")$previous_checkout_date, as.Date("2027-03-05"))
  # Cancelled bookings are ignored.
  expect_false("HM06" %in% drops$confirmation_code)
  # A shorter lead time moves the 2B drop to the day before.
  expect_equal(keycard_drops(sched_res(), lead_days = 1)$drop_date[
    keycard_drops(sched_res(), lead_days = 1)$confirmation_code == "HM05"
  ], as.Date("2027-03-06"))
})

test_that("cleaning_schedule lists checkouts, check-ins, and drops", {
  s <- cleaning_schedule(sched_res(), as.Date("2027-03-05"))
  expect_equal(s$event, c("checkout", "checkin", "keycard_drop", "checkout", "keycard_drop"))
  co_1a <- s[s$event == "checkout" & s$unit == "1A", ]
  expect_equal(co_1a$clean, "immediately")
  expect_equal(co_1a$next_guest_first_name, "Ben")
  expect_equal(co_1a$next_guests, 3L)
  co_2b <- s[s$event == "checkout" & s$unit == "2B", ]
  expect_equal(co_2b$clean, "anytime")
  expect_equal(co_2b$next_checkin_date, as.Date("2027-03-07"))
})

test_that("format_schedule produces the daily text schedule", {
  dates <- as.Date("2027-03-04") + 0:3
  txt <- format_schedule(cleaning_schedule(sched_res(), dates), dates = dates,
                         key_location = "Lobby")
  expect_equal(txt, c(
    "03-04", "",
    "03-05",
    "(1A)",
    "Check out: Ann 11:00 Clean immediately",
    "Check in: 2027-03-05 Ben(3) 15:00",
    "Drop Keycard : (1A) Ben Lobby",
    "(2B)",
    "Check out: Dan 11:00 Clean anytime of day",
    "Check in: 2027-03-07 Eve(2) 18:00",
    "Drop Keycard : (2B) Eve Lobby",
    "", "",
    "03-06", "",
    "03-07",
    "(2B)",
    "Check in: Eve(2)  18:00",
    "", ""
  ))
})

test_that("format_schedule lists day-before drops and unrelated check-ins", {
  dates <- as.Date(c("2027-02-28", "2027-03-01", "2027-03-19"))
  txt <- format_schedule(cleaning_schedule(sched_res(), dates), dates = dates)
  expect_equal(txt, c(
    "02-28", "DAY BEFORE KEY DROPS:", "Drop Keycard : (1A) Ann", "", "",
    "03-01", "(1A)", "Check in: Ann(2)  16:00", "",
    "DAY BEFORE KEY DROPS:", "Drop Keycard : (2B) Dan", "", "",
    "03-19", "DAY BEFORE KEY DROPS:", "Drop Keycard : (1A) Cat", "", ""
  ))
})

test_that("each check-in shows its own guest count (legacy bug)", {
  res <- sched_res()
  res$checkin_date[res$confirmation_code == "HM04"] <- as.Date("2027-03-01")
  dates <- as.Date("2027-03-01")
  txt <- format_schedule(cleaning_schedule(res, dates), dates = dates)
  expect_true(all(c("Check in: Ann(2)  16:00", "Check in: Dan(4)  16:00") %in% txt))
})

test_that("a check-in shown under a checkout is not repeated (legacy bug)", {
  dates <- as.Date("2027-03-05")
  txt <- format_schedule(cleaning_schedule(sched_res(), dates), dates = dates)
  expect_equal(sum(grepl("Ben", txt) & grepl("Check in", txt)), 1)
})

test_that("write_schedule writes the text to a file", {
  path <- withr::local_tempfile(fileext = ".txt")
  dates <- as.Date("2027-03-05")
  out <- write_schedule(cleaning_schedule(sched_res(), dates), path, dates = dates)
  expect_equal(out, path)
  expect_equal(readLines(path)[1:2], c("03-05", "(1A)"))
})

test_that("cleaning_schedule warns about overlapping bookings", {
  res <- sched_res()
  res$checkout_date[res$confirmation_code == "HM01"] <- as.Date("2027-03-07")
  expect_warning(cleaning_schedule(res, as.Date("2027-03-06")), "overlap")
  expect_no_warning(cleaning_schedule(res, as.Date("2027-03-20")))
})

test_that("find_overlaps reports overlapping pairs once", {
  res <- sched_res()
  expect_equal(nrow(find_overlaps(res)), 0)
  res$checkout_date[res$confirmation_code == "HM01"] <- as.Date("2027-03-07")
  ov <- find_overlaps(res)
  expect_equal(nrow(ov), 1)
  expect_equal(c(ov$confirmation_code, ov$other_confirmation_code), c("HM01", "HM02"))
  expect_equal(ov$nights_overlapping, 2L)
})

test_that("same_day_checkins finds bookings made on the arrival day", {
  res <- sched_res()
  out <- same_day_checkins(res, as.Date("2027-03-05"), tz = "UTC")
  expect_equal(out$confirmation_code, "HM02")
  msg <- format_same_day_message(out)
  expect_equal(msg, "TODAY THERE ARE SAME DAY CHECKINS\n(1A)\nBen (3) 3pm\n")
  # Time zone decides the booking day: 02:00 UTC on 5 Mar is 4 Mar in Los Angeles.
  expect_equal(nrow(same_day_checkins(res, as.Date("2027-03-05"), tz = "America/Los_Angeles")), 0)
  expect_null(format_same_day_message(same_day_checkins(res, as.Date("2027-03-06"), tz = "UTC")))
})

test_that("format_12h converts 24-hour times", {
  expect_equal(Rbnb:::format_12h(c("16:00", "18:30", "00:00", "12:00", "09:05", NA)),
               c("4pm", "6:30pm", "12am", "12pm", "9:05am", NA))
})

test_that("month_dates and next_n_days build date ranges", {
  expect_equal(range(month_dates("this", today = as.Date("2027-02-10"))),
               as.Date(c("2027-02-01", "2027-02-28")))
  expect_equal(range(month_dates("next", today = as.Date("2027-12-31"))),
               as.Date(c("2028-01-01", "2028-01-31")))
  expect_equal(next_n_days(3, today = as.Date("2027-12-30")),
               as.Date(c("2027-12-30", "2027-12-31", "2028-01-01")))
})

test_that("schedule functions check their input", {
  expect_error(cleaning_schedule(data.frame(x = 1), Sys.Date()), "missing column")
  expect_error(keycard_drops(1), "must be a data frame")
})
