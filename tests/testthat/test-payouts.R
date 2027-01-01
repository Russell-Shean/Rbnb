test_that("summarise_payouts totals by unit and month", {
  listings <- data.frame(room_id = c("1000000000000000001", "1000000000000000002"),
                         unit = c("1A", "2B"))
  res <- build_reservations(fake_mailbox(), listings = listings, tz = "Asia/Taipei",
                            include_cancelled = TRUE)
  out <- summarise_payouts(res)

  expect_named(out, c("unit", "period", "currency", "reservations", "nights", "guest_paid",
                      "accommodation", "cleaning_fee", "host_fee", "adjustments", "payout"))
  # The cancelled April booking in 1A is excluded.
  expect_false(any(out$unit == "1A" & out$period == "2027-04"))
  mar <- out[out$unit == "1A" & out$period == "2027-03", ]
  expect_equal(c(mar$reservations, mar$nights, mar$payout), c(1, 4, 13095))
  expect_equal(sum(out$payout), sum(res$payout[res$status == "confirmed"]))
})

test_that("summarise_payouts supports other periods and checks input", {
  res <- build_reservations(fake_mailbox(), tz = "Asia/Taipei")
  by_unit <- summarise_payouts(res, period = "all")
  expect_equal(unique(by_unit$period), "all")
  expect_equal(nrow(by_unit), length(unique(res$unit)))
  expect_equal(unique(summarise_payouts(res, period = "year")$period), "2027")
  expect_identical(summarize_payouts, summarise_payouts)
  expect_error(summarise_payouts(data.frame(unit = 1)), "missing column")
})
