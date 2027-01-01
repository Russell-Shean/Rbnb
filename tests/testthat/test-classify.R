test_that("classify_airbnb_emails keeps Airbnb emails and assigns types", {
  out <- classify_airbnb_emails(fake_mailbox(), tz = "Asia/Taipei")
  expect_false("x1" %in% out$id)
  types <- stats::setNames(out$type, out$id)
  expect_equal(unname(types[c("a1", "a2", "c2", "d2", "d3", "f3", "m1")]), c(
    "confirmation", "reminder", "cancellation", "change_request",
    "change_accepted", "change_accepted", "message"
  ))
  expect_equal(out$template[out$id == "a1"], "booking/host/ReservationHostConfirmationTemplate")
  expect_equal(attr(out$received_at, "tzone"), "Asia/Taipei")
  expect_equal(format(out$received_at[out$id == "a1"]), "2027-01-05 11:00:00")
  expect_equal(out$sender[out$id == "m1"], "express@airbnb.com")
})

test_that("email_template ignores trailing junk after the template name", {
  tpl <- "booking/host/ReservationHostReminderTemplate"
  junk <- base64enc::base64encode(c(charToRaw(tpl), as.raw(c(0x07, 0xdc))))
  body <- paste0("https://www.airbnb.com.tw/x?c=.pi80.pk", junk, "&euid=1")
  expect_equal(Rbnb:::email_template(c(body, "no link")), c(tpl, NA))
})

test_that("classify_airbnb_emails checks its input", {
  expect_error(classify_airbnb_emails(1), "must be a data frame")
  expect_error(classify_airbnb_emails(data.frame(id = 1)), "missing column")
})
