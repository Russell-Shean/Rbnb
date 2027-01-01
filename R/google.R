# Internal helpers for calling Google REST APIs.

# Builds an authenticated request to a Google API.
google_request <- function(url) {
  httr2::request(url) |>
    httr2::req_auth_bearer_token(google_access_token()) |>
    httr2::req_user_agent("Rbnb (https://github.com/Russell-Shean/Rbnb)") |>
    httr2::req_retry(max_tries = 3) |>
    httr2::req_error(body = google_error_body)
}

# Extracts Google's error message so failures are readable.
google_error_body <- function(resp) {
  body <- tryCatch(httr2::resp_body_json(resp), error = function(e) NULL)
  body$error$message %||% body$error_description
}

# Decodes base64url data (as used by the Gmail API) to a UTF-8 string.
decode_base64url <- function(x) {
  if (is.null(x) || !nzchar(x)) {
    return("")
  }
  x <- chartr("-_", "+/", x)
  padding <- (4 - nchar(x) %% 4) %% 4
  x <- paste0(x, strrep("=", padding))
  out <- rawToChar(base64enc::base64decode(x))
  Encoding(out) <- "UTF-8"
  iconv(out, "UTF-8", "UTF-8", sub = "")
}
