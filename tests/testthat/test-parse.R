test_that("parse_confirmations extracts booking details", {
  out <- parse_confirmations(fake_mailbox(), tz = "Asia/Taipei")
  a <- out[out$confirmation_code == "HMAAAA0001", ]
  expect_equal(nrow(a), 1)
  expect_equal(a$guest_name, "AliceWong")
  expect_equal(a$guest_first_name, "Alice")
  expect_equal(a$room_id, "1000000000000000001")
  expect_equal(a$listing_title, "Test Loft One")
  expect_equal(a$thread_id, "9000000001")
  expect_equal(a$checkin_date, as.Date("2027-03-10"))
  expect_equal(a$checkout_date, as.Date("2027-03-14"))
  expect_equal(c(a$checkin_time, a$checkout_time), c("16:00", "11:00"))
  expect_equal(c(a$adults, a$children, a$infants, a$guests), c(2L, 1L, 0L, 3L))

  b <- out[out$confirmation_code == "HMBBBB0002", ]
  expect_equal(b$checkin_time, "00:00")
})

test_that("parse_reminders infers the year and skips interstitial tips", {
  out <- parse_reminders(fake_mailbox(), tz = "Asia/Taipei")
  b <- out[out$confirmation_code == "HMBBBB0002", ]
  expect_equal(b$checkin_date, as.Date("2027-01-02"))
  expect_equal(b$checkout_date, as.Date("2027-01-04"))
  expect_equal(b$checkin_time, "21:00")
  expect_equal(b$guest_first_name, "Bob")
  expect_true(is.na(b$guest_name))

  a <- out[out$confirmation_code == "HMAAAA0001", ]
  expect_equal(c(a$checkin_time, a$checkout_time), c("15:00", "12:00"))
  expect_equal(a$listing_title, "TEST LOFT ONE")
  expect_equal(a$guests, 3L)
})

test_that("parse_cancellations reads codes from subjects", {
  out <- parse_cancellations(fake_mailbox(), tz = "Asia/Taipei")
  expect_equal(out$confirmation_code, "HMCCCC0003")
})

test_that("parse_change_requests handles date and guest-count changes", {
  out <- parse_change_requests(fake_mailbox(), tz = "Asia/Taipei")
  d <- out[out$email_id == "d2", ]
  expect_equal(d$guest_name, "Dana Lee")
  expect_equal(d$listing_title, "Test Suite Two")
  expect_equal(d$original_checkin_date, as.Date("2027-05-01"))
  expect_equal(d$requested_checkout_date, as.Date("2027-05-07"))
  expect_equal(c(d$original_guests, d$requested_guests), c(2L, 3L))

  f <- out[out$email_id == "f2", ]
  expect_true(is.na(f$original_checkin_date))
  expect_equal(f$requested_guests, 2L)
})

test_that("parse_confirmed_changes reads the thread and guest", {
  out <- parse_confirmed_changes(fake_mailbox(), tz = "Asia/Taipei")
  expect_equal(out$thread_id, c("9000000004", "9000000006"))
  expect_equal(out$guest_first_name, c("Dana", "Fay"))
})
