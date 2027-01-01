# Mocks the Drive API. `existing` is the ID returned by the name lookup (or
# NULL). Records each request's method, URL, and body.
local_fake_drive <- function(existing = NULL, env = parent.frame()) {
  log <- new.env()
  log$reqs <- list()
  testthat::local_mocked_bindings(google_access_token = function() "fake-token", .env = env)
  httr2::local_mocked_responses(function(req) {
    body <- req$body$data
    if (is.character(body) && length(body) == 1 && file.exists(body)) {
      body <- readBin(body, "raw", file.size(body))
    }
    log$reqs <- c(log$reqs, list(list(method = req$method %||% "GET", url = req$url, body = body)))
    if (grepl("googleapis\\.com/drive/v3/files\\?", req$url)) {
      files <- if (is.null(existing)) list() else list(list(id = existing, name = "x"))
      return(json_response(list(files = files)))
    }
    if (grepl("/permissions", req$url)) {
      return(json_response(list(id = "perm")))
    }
    json_response(list(id = existing %||% "new-id", name = "Schedule",
                       webViewLink = "https://docs.google.com/document/d/new-id"))
  }, env = env)
  log
}

test_that("drive_upload creates and converts a new file", {
  path <- withr::local_tempfile(fileext = ".txt")
  writeLines("03-05\n(1A)", path)
  log <- local_fake_drive()
  out <- drive_upload(path, folder_id = "folder1", name = "Schedule")

  expect_equal(out$id, "new-id")
  expect_match(out$link, "docs.google.com")
  expect_length(log$reqs, 2)
  expect_match(log$reqs[[1]]$url, "in%20parents", fixed = TRUE)
  create <- log$reqs[[2]]
  expect_match(create$url, "upload/drive/v3/files?uploadType=multipart", fixed = TRUE)
  body <- rawToChar(create$body)
  expect_match(body, '"mimeType":"application/vnd.google-apps.document"', fixed = TRUE)
  expect_match(body, '"parents":["folder1"]', fixed = TRUE)
  expect_match(body, "(1A)", fixed = TRUE)
})

test_that("drive_upload replaces an existing file with the same name", {
  path <- withr::local_tempfile(fileext = ".xlsx")
  writeBin(as.raw(1:10), path)
  log <- local_fake_drive(existing = "old-id")
  out <- drive_upload(path, folder_id = "folder1", name = "Invoice", share = TRUE)
  expect_equal(out$id, "old-id")
  update <- log$reqs[[2]]
  expect_equal(update$method, "PATCH")
  expect_match(update$url, "files/old-id?uploadType=media", fixed = TRUE)
  expect_equal(update$body, as.raw(1:10))
  # Sharing only happens on creation.
  expect_false(any(grepl("permissions", vapply(log$reqs, `[[`, "", "url"))))
})

test_that("drive_upload can share and skip conversion", {
  path <- withr::local_tempfile(fileext = ".csv")
  writeLines("a,b", path)
  log <- local_fake_drive()
  drive_upload(path, folder_id = "f", convert = "none", share = TRUE)
  expect_false(grepl("mimeType", rawToChar(log$reqs[[2]]$body)))
  expect_match(log$reqs[[3]]$url, "new-id/permissions")
  expect_error(drive_upload("no-such-file.txt", "f"), "doesn't exist")
})

test_that("drive_find escapes quotes in names", {
  log <- local_fake_drive()
  Rbnb:::drive_find("Ann's schedule", "f")
  expect_match(utils::URLdecode(log$reqs[[1]]$url), "name = 'Ann\\'s schedule'", fixed = TRUE)
})
