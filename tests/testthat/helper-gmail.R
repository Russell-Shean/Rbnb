# Helpers for building fake Gmail API responses.

b64url <- function(x) {
  out <- base64enc::base64encode(charToRaw(enc2utf8(x)))
  out <- chartr("+/", "-_", out)
  sub("=+$", "", out)
}

fake_message <- function(id, subject = paste("Subject", id), body = paste("Body", id),
                         from = "Airbnb <automated@airbnb.com>",
                         date = "Fri, 02 May 2025 05:58:58 +0000") {
  list(
    id = id,
    payload = list(
      mimeType = "multipart/alternative",
      headers = list(
        list(name = "From", value = from),
        list(name = "Subject", value = subject),
        list(name = "Date", value = date)
      ),
      parts = list(
        list(mimeType = "text/html", body = list(data = b64url(paste0("<p>", body, "</p>")))),
        list(mimeType = "text/plain", body = list(data = b64url(body)))
      )
    )
  )
}

json_response <- function(x) {
  httr2::response_json(body = x)
}

# Mocks the Gmail API. `pages` is a list of character vectors of message IDs,
# returned one page at a time. Records requested URLs in `log`.
local_fake_gmail <- function(pages, messages = list(), env = parent.frame()) {
  log <- new.env()
  log$urls <- character()
  testthat::local_mocked_bindings(google_access_token = function() "fake-token", .env = env)
  httr2::local_mocked_responses(function(req) {
    log$urls <- c(log$urls, req$url)
    if (grepl("/messages\\?", req$url)) {
      token <- httr2::url_parse(req$url)$query$pageToken
      page <- if (is.null(token)) 1L else as.integer(token)
      body <- list(messages = lapply(pages[[page]], function(id) list(id = id)))
      if (page < length(pages)) body$nextPageToken <- as.character(page + 1L)
      return(json_response(body))
    }
    id <- sub("\\?.*$", "", basename(req$url))
    json_response(messages[[id]] %||% fake_message(id))
  }, env = env)
  log
}
