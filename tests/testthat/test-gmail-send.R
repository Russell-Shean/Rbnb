decode_sent <- function(raw_b64url) {
  rawToChar(base64enc::base64decode(chartr("-_", "+/", raw_b64url)))
}

test_that("gmail_send builds and sends a plain-text message", {
  sent <- NULL
  local_mocked_bindings(google_access_token = function() "fake-token")
  httr2::local_mocked_responses(function(req) {
    expect_match(req$url, "/messages/send")
    sent <<- req$body$data$raw
    json_response(list(id = "msg-1"))
  })
  id <- gmail_send(c("a@example.com", "b@example.com"), "Invoice 發票", "Hello 你好",
                   cc = "c@example.com")
  expect_equal(id, "msg-1")
  msg <- decode_sent(sent)
  expect_match(msg, "To: a@example.com, b@example.com", fixed = TRUE)
  expect_match(msg, "Cc: c@example.com", fixed = TRUE)
  expect_match(msg, "Subject: =?UTF-8?B?", fixed = TRUE)
  body_b64 <- sub("(?s).*base64\r\n\r\n", "", msg, perl = TRUE)
  expect_equal(rawToChar(base64enc::base64decode(body_b64)), enc2utf8("Hello 你好"))
})

test_that("gmail_send attaches files", {
  path <- withr::local_tempfile(fileext = ".csv")
  writeLines("unit,amount\n1A,1200", path)
  sent <- NULL
  local_mocked_bindings(google_access_token = function() "fake-token")
  httr2::local_mocked_responses(function(req) {
    sent <<- req$body$data$raw
    json_response(list(id = "msg-2"))
  })
  gmail_send("a@example.com", "Payments", "See attached", attachments = path)
  msg <- decode_sent(sent)
  expect_match(msg, "multipart/mixed", fixed = TRUE)
  expect_match(msg, paste0('filename="', basename(path), '"'), fixed = TRUE)
  expect_match(msg, "Content-Type: text/csv", fixed = TRUE)
})

test_that("gmail_send checks its input", {
  expect_error(gmail_send(character(), "s", "b"), "at least one")
  expect_error(gmail_send("a@example.com", "s", "b", attachments = "missing.pdf"), "not found")
})

test_that("header encoding leaves ASCII alone", {
  expect_equal(Rbnb:::encode_header("Invoice"), "Invoice")
  expect_match(Rbnb:::encode_header("發票"), "^=\\?UTF-8\\?B\\?")
})
