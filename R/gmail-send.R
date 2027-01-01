#' Send an email with Gmail
#'
#' Sends a plain-text email, optionally with attachments, from the Gmail
#' account Rbnb is authorised for.
#'
#' @param to,cc,bcc Recipient email addresses (character vectors).
#' @param subject The subject line.
#' @param body The message text.
#' @param attachments Optional paths of files to attach.
#' @returns The Gmail message ID, invisibly.
#' @seealso [rbnb_auth()]; the token needs the `gmail.send` scope.
#' @export
#' @examples
#' \dontrun{
#' gmail_send(
#'   to = "cleaner@example.com",
#'   subject = "This month's invoice",
#'   body = "Hi! The invoice is attached.",
#'   attachments = "invoice.xlsx"
#' )
#' }
gmail_send <- function(to, subject, body, attachments = NULL, cc = NULL, bcc = NULL) {
  if (length(to) == 0 || !all(nzchar(to))) {
    cli::cli_abort("{.arg to} must contain at least one email address.")
  }
  missing <- if (is.null(attachments)) character() else attachments[!file.exists(attachments)]
  if (length(missing) > 0) {
    cli::cli_abort("Attachment{?s} not found: {.file {missing}}.")
  }
  raw <- mime_message(to, subject, body, attachments, cc, bcc)
  resp <- google_request(paste0(gmail_api, "/messages/send")) |>
    httr2::req_body_json(list(raw = encode_base64url(raw))) |>
    httr2::req_perform() |>
    httr2::resp_body_json()
  cli::cli_inform("Sent {.val {subject}} to {length(to)} recipient{?s}.")
  invisible(resp$id)
}

# Builds an RFC 2822 message as a raw vector.
mime_message <- function(to, subject, body, attachments = NULL, cc = NULL, bcc = NULL) {
  headers <- c(
    paste0("To: ", paste(to, collapse = ", ")),
    if (length(cc) > 0) paste0("Cc: ", paste(cc, collapse = ", ")),
    if (length(bcc) > 0) paste0("Bcc: ", paste(bcc, collapse = ", ")),
    paste0("Subject: ", encode_header(subject)),
    "MIME-Version: 1.0"
  )
  text_part <- c(
    "Content-Type: text/plain; charset=UTF-8",
    "Content-Transfer-Encoding: base64",
    "",
    wrap_base64(base64enc::base64encode(charToRaw(enc2utf8(body))))
  )
  if (length(attachments) == 0) {
    lines <- c(headers, text_part)
  } else {
    boundary <- paste0("rbnb-", paste(sample(c(letters, 0:9), 24, replace = TRUE), collapse = ""))
    parts <- lapply(attachments, function(path) {
      c(
        paste0("--", boundary),
        paste0("Content-Type: ", upload_media_type(path), "; name=\"", basename(path), "\""),
        paste0("Content-Disposition: attachment; filename=\"", basename(path), "\""),
        "Content-Transfer-Encoding: base64",
        "",
        wrap_base64(base64enc::base64encode(readBin(path, "raw", file.size(path))))
      )
    })
    lines <- c(
      headers,
      paste0("Content-Type: multipart/mixed; boundary=\"", boundary, "\""),
      "",
      paste0("--", boundary),
      text_part,
      unlist(parts),
      paste0("--", boundary, "--")
    )
  }
  charToRaw(enc2utf8(paste(lines, collapse = "\r\n")))
}

# RFC 2047 encoding for non-ASCII header values.
encode_header <- function(x) {
  if (!grepl("[^\\x01-\\x7f]", x, perl = TRUE)) {
    return(x)
  }
  paste0("=?UTF-8?B?", base64enc::base64encode(charToRaw(enc2utf8(x))), "?=")
}

wrap_base64 <- function(x) {
  if (!nzchar(x)) {
    return("")
  }
  starts <- seq(1, nchar(x), by = 76)
  substring(x, starts, pmin(starts + 75, nchar(x)))
}

encode_base64url <- function(raw) {
  x <- base64enc::base64encode(raw)
  sub("=+$", "", chartr("+/", "-_", x))
}
