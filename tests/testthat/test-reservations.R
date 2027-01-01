test_that("build_reservations combines emails into one row per booking", {
  res <- build_reservations(fake_mailbox(), tz = "Asia/Taipei")
  expect_setequal(res$confirmation_code, c(
    "HMAAAA0001", "HMBBBB0002", "HMDDDD0004", "HMEEEE0005", "HMFFFF0006", "HMGGGG0007"
  ))
  expect_true(all(res$status == "confirmed"))
  expect_false(is.unsorted(res$checkin_date))
  row <- function(code) res[res$confirmation_code == code, ]

  # The newer reminder's times win; the full name comes from the confirmation.
  a <- row("HMAAAA0001")
  expect_equal(c(a$checkin_time, a$checkout_time), c("15:00", "12:00"))
  expect_equal(a$guest_name, "AliceWong")
  expect_equal(a$source, "reminder")
  expect_equal(a$nights, 4L)

  # Accepted date and guest change is applied.
  d <- row("HMDDDD0004")
  expect_equal(c(d$checkin_date, d$checkout_date), as.Date(c("2027-05-02", "2027-05-07")))
  expect_equal(d$guests, 3L)
  expect_true(d$changed)
  expect_equal(d$source, "change_accepted")

  # Unaccepted request is ignored.
  e <- row("HMEEEE0005")
  expect_equal(e$checkin_date, as.Date("2027-06-01"))
  expect_false(e$changed)

  # Guest-count-only change is applied.
  f <- row("HMFFFF0006")
  expect_equal(f$guests, 2L)
  expect_equal(f$checkin_date, as.Date("2027-07-01"))
  expect_true(f$changed)

  # Reminder-only booking is included.
  g <- row("HMGGGG0007")
  expect_equal(g$checkin_date, as.Date("2027-02-13"))
  expect_equal(g$unit, "TEST STUDIO THREE")
})

test_that("build_reservations can keep cancelled bookings", {
  res <- build_reservations(fake_mailbox(), tz = "Asia/Taipei", include_cancelled = TRUE)
  expect_equal(res$status[res$confirmation_code == "HMCCCC0003"], "cancelled")
})

test_that("a change is not applied when a later reminder already has it", {
  box <- dplyr::bind_rows(
    fake_mailbox(),
    fake_reminder("d4", "2027-04-28 03:00:00", "HMDDDD0004", "Dana",
                  "1000000000000000002", "Test Suite Two",
                  "5月2日 週日", "5月6日 週四", thread = "9000000004")
  )
  d <- build_reservations(box, tz = "Asia/Taipei")
  d <- d[d$confirmation_code == "HMDDDD0004", ]
  expect_equal(d$checkout_date, as.Date("2027-05-06"))
  expect_equal(d$source, "reminder")
})

test_that("listings map room IDs to unit names", {
  listings <- data.frame(
    room_id = c("1000000000000000001", "1000000000000000002"),
    unit = c("1A", "2B")
  )
  res <- build_reservations(fake_mailbox(), listings = listings, tz = "Asia/Taipei")
  expect_equal(res$unit[res$confirmation_code == "HMAAAA0001"], "1A")
  expect_equal(res$unit[res$confirmation_code == "HMDDDD0004"], "2B")
  expect_equal(res$unit[res$confirmation_code == "HMGGGG0007"], "TEST STUDIO THREE")
  expect_error(build_reservations(fake_mailbox(), listings = data.frame(x = 1)), "room_id")
})

test_that("build_reservations handles a mailbox with no bookings", {
  box <- fake_mailbox()[fake_mailbox()$id %in% c("m1", "x1"), ]
  res <- build_reservations(box, tz = "Asia/Taipei")
  expect_equal(nrow(res), 0)
  expect_true("confirmation_code" %in% names(res))
})

test_that("airbnb_listings lists rooms with their latest title", {
  out <- airbnb_listings(fake_mailbox(), tz = "Asia/Taipei")
  expect_setequal(out$room_id, paste0("100000000000000000", 1:3))
  one <- out[out$room_id == "1000000000000000001", ]
  expect_equal(one$reservations, 4L)
  expect_equal(one$listing_title, "TEST LOFT ONE")
})

test_that("without listings, a renamed listing keeps one unit name", {
  box <- dplyr::bind_rows(
    fake_mailbox(),
    fake_confirmation("r1", "2027-03-08 03:00:00", "HMRRRR0008", "Rae Sun", "Rae",
                      "1000000000000000001", "Test Loft One Renamed",
                      "2027年8月1日 週日", "2027年8月3日 週二", thread = "9000000008")
  )
  res <- build_reservations(box, tz = "Asia/Taipei")
  loft <- res[res$room_id == "1000000000000000001", ]
  expect_equal(unique(loft$unit), "Test Loft One Renamed")
  expect_true("Test Loft One" %in% loft$listing_title)
})

test_that("build_reservations records booking time and unresolved changes", {
  res <- build_reservations(fake_mailbox(), tz = "Asia/Taipei")
  a <- res[res$confirmation_code == "HMAAAA0001", ]
  expect_equal(format(a$booked_at, tz = "UTC"), "2027-01-05 03:00:00")
  expect_false(any(res$unresolved_change))

  # A change the host proposed: accepted, but no request email describes it.
  box <- dplyr::bind_rows(
    fake_mailbox(),
    fake_change_accepted("g2", "2027-02-11 03:00:00", "Gus", "Test Studio Three",
                         "9000000007", subject = "你的預訂變更已接受")
  )
  res <- build_reservations(box, tz = "Asia/Taipei")
  g <- res[res$confirmation_code == "HMGGGG0007", ]
  expect_true(g$unresolved_change)
  expect_false(g$changed)
})
