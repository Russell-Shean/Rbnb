pay_res <- function() {
  tibble::tibble(
    confirmation_code = c("HM01", "HM02", "HM03", "HM04"),
    status = c("confirmed", "confirmed", "confirmed", "cancelled"),
    unit = c("1A", "1A", "2B", "2B"),
    guest_first_name = c("Ann", "Ben", "Cat", "Dan"),
    checkin_date = as.Date(c("2025-08-28", "2025-09-02", "2025-08-30", "2025-09-10")),
    checkout_date = as.Date(c("2025-08-31", "2025-09-05", "2025-09-02", "2025-09-12"))
  )
}

test_that("payment_schedule lists cleanings and key card drops", {
  pay <- payment_schedule(pay_res(), cleaning_fee = 1000, keycard_fee = 100)
  expect_named(pay, c("date", "unit", "type", "confirmation_code", "amount"))
  cleanings <- pay[pay$type == "cleaning", ]
  expect_equal(cleanings$date, as.Date(c("2025-08-31", "2025-09-02", "2025-09-05")))
  expect_true(all(cleanings$amount == 1000))
  # Cancelled HM04 is not paid.
  expect_false("HM04" %in% pay$confirmation_code)
  # Ben's card is dropped at Ann's checkout (2-day gap); Ann's the day before.
  drops <- pay[pay$type == "keycard_drop", ]
  expect_equal(drops$date[drops$confirmation_code == "HM02"], as.Date("2025-08-31"))
  expect_equal(drops$date[drops$confirmation_code == "HM01"], as.Date("2025-08-27"))
  expect_false(is.unsorted(pay$date))
})

test_that("fees can change over time and per unit", {
  fees <- data.frame(
    from = as.Date(c("2000-01-01", "2025-09-01", "2025-09-01")),
    fee = c(1000, 1200, 1500),
    unit = c(NA, NA, "2B")
  )
  pay <- payment_schedule(pay_res(), cleaning_fee = fees)
  cl <- pay[pay$type == "cleaning", ]
  expect_equal(cl$amount[cl$confirmation_code == "HM01"], 1000)
  expect_equal(cl$amount[cl$confirmation_code == "HM02"], 1200)
  expect_equal(cl$amount[cl$confirmation_code == "HM03"], 1500)
  expect_true(all(pay$amount[pay$type == "keycard_drop"] == 0))

  late <- data.frame(from = as.Date("2030-01-01"), fee = 5)
  expect_true(all(payment_schedule(pay_res(), cleaning_fee = late)$amount == 0))
  expect_error(payment_schedule(pay_res(), cleaning_fee = "a lot"), "cleaning_fee")
})

test_that("payment_schedule can keep only some dates", {
  pay <- payment_schedule(pay_res(), 1000, 100, dates = month_dates("this", as.Date("2025-09-15")))
  expect_true(all(format(pay$date, "%m") == "09"))
})

test_that("invoice_table has one row per day and one column per unit", {
  pay <- payment_schedule(pay_res(), cleaning_fee = 1000, keycard_fee = 100)
  dates <- as.Date("2025-08-31") + 0:2
  inv <- invoice_table(pay, dates)
  expect_named(inv, c("date", "1A", "2B", "keycards", "keycard_units"))
  expect_equal(inv$date, dates)
  expect_equal(inv[["1A"]], c(1000, 0, 0))
  expect_equal(inv[["2B"]], c(0, 0, 1000))
  expect_equal(inv$keycards, c(100, 0, 0))
  expect_equal(inv$keycard_units, c("1A", "", ""))
  expect_named(invoice_table(pay, dates, units = "2B"),
               c("date", "2B", "keycards", "keycard_units"))
  expect_error(invoice_table(data.frame(x = 1), dates), "payment_schedule")
})

test_that("write_invoice_xlsx writes totals for each unit group", {
  res <- pay_res()
  res$unit[res$confirmation_code == "HM01"] <- "1B"
  pay <- payment_schedule(res, cleaning_fee = 1000, keycard_fee = 100)
  dates <- seq(as.Date("2025-08-27"), as.Date("2025-09-05"), by = "day")
  path <- withr::local_tempfile(fileext = ".xlsx")
  expect_equal(write_invoice_xlsx(pay, path, dates, unit_groups = list(c("1A", "1B"))), path)

  wb <- openxlsx::loadWorkbook(path)
  expect_equal(names(wb), "Invoice")
  expect_equal(unlist(wb$worksheets[[1]]$mergeCells), '<mergeCell ref="B13:C13"/>')
  sheet <- wb$worksheets[[1]]$sheet_data
  expect_setequal(sheet$f[!is.na(sheet$f)],
                  c("<f>SUM(B2:C11)</f>", "<f>SUM(D2:D11)</f>", "<f>SUM(E2:E11)</f>"))

  x <- openxlsx::read.xlsx(path, check.names = FALSE, sep.names = " ")
  expect_equal(names(x), c("Date", "1A", "1B", "2B", "Keycards", "Keycard drops"))
  expect_equal(sum(x[["1A"]] + x[["1B"]] + x[["2B"]], na.rm = TRUE), 3000)
})
