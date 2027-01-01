test_that("line_push sends text to the LINE push API", {
  reqs <- list()
  httr2::local_mocked_responses(function(req) {
    reqs[[length(reqs) + 1]] <<- req
    httr2::response(status_code = 200)
  })
  n <- line_push("C123", "Hello\nWorld", token = "tok")
  expect_equal(n, 1L)
  expect_equal(reqs[[1]]$url, "https://api.line.me/v2/bot/message/push")
  headers <- httr2::req_get_headers(reqs[[1]], redacted = "reveal")
  expect_equal(headers$Authorization, "Bearer tok")
  body <- reqs[[1]]$body$data
  expect_equal(body$to, "C123")
  expect_equal(body$messages[[1]], list(type = "text", text = "Hello\nWorld"))
})

test_that("line_push splits long text into messages and batches", {
  reqs <- list()
  httr2::local_mocked_responses(function(req) {
    reqs[[length(reqs) + 1]] <<- req
    httr2::response(status_code = 200)
  })
  line <- strrep("x", 3000)
  text <- paste(rep(line, 7), collapse = "\n")
  n <- line_push("C123", text, token = "tok")
  expect_equal(n, 7L)
  expect_length(reqs, 2)
  expect_length(reqs[[1]]$body$data$messages, 5)
  expect_length(reqs[[2]]$body$data$messages, 2)
  expect_true(all(nchar(vapply(reqs[[1]]$body$data$messages, `[[`, "", "text")) <= 5000))
})

test_that("line_push skips empty text and needs a token", {
  expect_equal(line_push("C123", NULL, token = "tok"), 0L)
  expect_equal(line_push("C123", "", token = "tok"), 0L)
  expect_error(line_push("C123", "hi", token = ""), "access token")
})

test_that("split_text keeps pieces under the limit and preserves text", {
  text <- paste(c("a", strrep("b", 12), "c", "d"), collapse = "\n")
  pieces <- Rbnb:::split_text(text, 5)
  expect_true(all(nchar(pieces) <= 5))
  expect_equal(gsub("\n", "", paste(pieces, collapse = "")), gsub("\n", "", text))
  expect_equal(Rbnb:::split_text("short", 5000), "short")
})
