test_that("decode_base64url handles URL-safe alphabet, padding, and UTF-8", {
  text <- "預訂已確認 -Ann於6月22日抵達 ??>>"
  expect_equal(Rbnb:::decode_base64url(b64url(text)), text)
  expect_equal(Rbnb:::decode_base64url(NULL), "")
  expect_equal(Rbnb:::decode_base64url(""), "")
})

test_that("gmail_message_body prefers plain text, searching nested parts", {
  nested <- list(
    mimeType = "multipart/mixed",
    parts = list(list(
      mimeType = "multipart/alternative",
      parts = list(
        list(mimeType = "text/html", body = list(data = b64url("<b>html</b>"))),
        list(mimeType = "text/plain", body = list(data = b64url("plain")))
      )
    ))
  )
  expect_equal(Rbnb:::gmail_message_body(nested), "plain")

  html_part <- list(mimeType = "text/html", body = list(data = b64url("<b>x</b>")))
  html_only <- list(parts = list(html_part))
  expect_equal(Rbnb:::gmail_message_body(html_only), "<b>x</b>")

  single <- list(mimeType = "text/plain", body = list(data = b64url("single")))
  expect_equal(Rbnb:::gmail_message_body(single), "single")
})

test_that("fetch_airbnb_emails pages through results and parses messages", {
  log <- local_fake_gmail(pages = list(c("m3", "m2"), c("m1")))

  emails <- fetch_airbnb_emails()

  expect_s3_class(emails, "tbl_df")
  expect_named(emails, c("id", "from", "subject", "date", "body"))
  expect_equal(emails$id, c("m3", "m2", "m1"))
  expect_equal(emails$body[1], "Body m3")
  expect_equal(emails$from[1], "Airbnb <automated@airbnb.com>")
  expect_match(log$urls[1], "q=from%3Aairbnb.com", fixed = TRUE)
})

test_that("fetch_airbnb_emails adds an `after` date to the query", {
  log <- local_fake_gmail(pages = list(character()))
  emails <- fetch_airbnb_emails(after = as.Date("2025-01-31"))
  expect_equal(nrow(emails), 0)
  expect_match(log$urls[1], "after%3A2025%2F01%2F31", fixed = TRUE)
})

test_that("fetch_airbnb_emails only downloads emails newer than the cache", {
  cache <- withr::local_tempfile(fileext = ".json")
  local_fake_gmail(pages = list(c("m2", "m1")))
  first <- fetch_airbnb_emails(cache = cache)
  expect_equal(first$id, c("m2", "m1"))

  log <- local_fake_gmail(pages = list(c("m4", "m3", "m2", "m1")))
  second <- fetch_airbnb_emails(cache = cache)

  expect_equal(second$id, c("m4", "m3", "m2", "m1"))
  downloaded <- grep("/messages/", log$urls, value = TRUE)
  expect_length(downloaded, 2)
  expect_equal(read_email_json(cache)$id, c("m4", "m3", "m2", "m1"))
})

test_that("fetch_airbnb_emails respects max_messages", {
  local_fake_gmail(pages = list(c("m3", "m2", "m1")))
  expect_equal(fetch_airbnb_emails(max_messages = 2)$id, c("m3", "m2"))
})

test_that("fetch_airbnb_emails skips messages that fail to download", {
  local_mocked_bindings(google_access_token = function() "fake-token")
  httr2::local_mocked_responses(function(req) {
    if (grepl("/messages\\?", req$url)) {
      return(json_response(list(messages = list(list(id = "ok"), list(id = "bad")))))
    }
    if (grepl("/bad", req$url)) {
      return(httr2::response(status_code = 404))
    }
    json_response(fake_message("ok"))
  })
  expect_warning(emails <- fetch_airbnb_emails(), "bad")
  expect_equal(emails$id, "ok")
})

test_that("read_email_json reads legacy files and validates fields", {
  path <- withr::local_tempfile(fileext = ".json")
  jsonlite::write_json(
    list(list(id = "1", from = "a", subject = "s", date = "d", body = "b", extra = 1)),
    path, auto_unbox = TRUE
  )
  out <- read_email_json(path)
  expect_named(out, c("id", "from", "subject", "date", "body"))

  writeLines("[]", path)
  expect_equal(nrow(read_email_json(path)), 0)

  jsonlite::write_json(list(list(id = "1")), path, auto_unbox = TRUE)
  expect_error(read_email_json(path), "missing")
})
