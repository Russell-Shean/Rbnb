test_that("airbnb_locale returns the zh-TW rules", {
  expect_equal(airbnb_locales(), "zh-TW")
  loc <- airbnb_locale()
  expect_equal(loc$code, "zh-TW")
  expect_true(all(c("confirmation", "reminder", "cancellation") %in% names(loc$subject)))
  expect_error(airbnb_locale("xx"), "must be one of")
})

test_that("custom locales are validated", {
  loc <- airbnb_locale()
  expect_identical(Rbnb:::as_locale(loc), loc)
  loc$date <- NULL
  expect_error(Rbnb:::as_locale(loc), "missing pattern")
  expect_error(Rbnb:::as_locale(1), "must be a locale code")
})
