gmail_api <- "https://gmail.googleapis.com/gmail/v1/users/me"

#' Download Airbnb emails from Gmail
#'
#' Searches your Gmail for Airbnb emails and downloads each one's sender,
#' subject, date, and body. Pass a `cache` file to make later calls
#' incremental: emails already in the cache are not downloaded again, and new
#' ones are added to it.
#'
#' @param query A [Gmail search
#'   query](https://support.google.com/mail/answer/7190). The default finds
#'   every email from Airbnb.
#' @param after Optional date. Only emails received on or after this date are
#'   searched.
#' @param cache Optional path to a JSON file of previously downloaded emails.
#'   It is read (if it exists) and rewritten with the combined result. The
#'   format matches [read_email_json()], so an existing
#'   `emails_from_api.json` from the staycasa scripts can be used directly.
#'   The file contains guests' personal details: keep it out of public
#'   repositories.
#' @param max_messages Maximum number of new emails to download.
#' @returns A tibble with one row per email, newest first, and columns `id`,
#'   `from`, `subject`, `date` (the raw `Date` header), and `body` (plain text
#'   if available, otherwise HTML).
#' @seealso [rbnb_auth()] to authorise, [read_email_json()] to load a cache
#'   file without contacting Gmail.
#' @export
#' @examples
#' \dontrun{
#' emails <- fetch_airbnb_emails(cache = "data/airbnb_emails.json")
#' }
fetch_airbnb_emails <- function(query = "from:airbnb.com",
                                after = NULL,
                                cache = NULL,
                                max_messages = Inf) {
  if (!is.null(after)) {
    query <- paste0(query, " after:", format(as.Date(after), "%Y/%m/%d"))
  }

  cached <- if (!is.null(cache) && file.exists(cache)) {
    read_email_json(cache)
  } else {
    empty_emails()
  }

  ids <- gmail_list_ids(query, known_ids = cached$id, max_messages = max_messages)

  new <- vector("list", length(ids))
  cli::cli_progress_bar("Downloading emails", total = length(ids))
  for (i in seq_along(ids)) {
    new[[i]] <- tryCatch(
      gmail_get_message(ids[[i]]),
      httr2_http = function(e) {
        cli::cli_warn("Skipping message {.val {ids[[i]]}}: {conditionMessage(e)}")
        NULL
      }
    )
    cli::cli_progress_update()
  }
  cli::cli_progress_done()
  new <- do.call(rbind, c(list(empty_emails()), new))
  cli::cli_inform("Downloaded {nrow(new)} new email{?s}.")

  emails <- rbind(new, cached)
  emails <- emails[!duplicated(emails$id), , drop = FALSE]

  if (!is.null(cache)) {
    write_email_json(emails, cache)
  }
  emails
}

#' Read emails saved as JSON
#'
#' Reads a JSON file of emails written by [fetch_airbnb_emails()] (its `cache`
#' file), or by the earlier staycasa `01_get_all_emails.py` script.
#'
#' @param path Path to the JSON file: an array of objects with `id`, `from`,
#'   `subject`, `date`, and `body` fields.
#' @returns A tibble with columns `id`, `from`, `subject`, `date`, and `body`.
#' @export
#' @examples
#' path <- tempfile(fileext = ".json")
#' writeLines('[{"id": "1", "from": "Airbnb <automated@airbnb.com>",
#'   "subject": "Hello", "date": "Fri, 02 May 2025 05:58:58 +0000",
#'   "body": "Hi"}]', path)
#' read_email_json(path)
read_email_json <- function(path) {
  raw <- jsonlite::fromJSON(path, simplifyVector = TRUE)
  if (length(raw) == 0) {
    return(empty_emails())
  }
  missing <- setdiff(email_columns, names(raw))
  if (length(missing) > 0) {
    cli::cli_abort("{.file {path}} is missing field{?s} {.field {missing}}.")
  }
  tibble::as_tibble(lapply(raw[email_columns], as.character))
}

email_columns <- c("id", "from", "subject", "date", "body")

empty_emails <- function() {
  tibble::as_tibble(
    stats::setNames(rep(list(character()), length(email_columns)), email_columns)
  )
}

write_email_json <- function(emails, path) {
  dir.create(dirname(path), showWarnings = FALSE, recursive = TRUE)
  jsonlite::write_json(emails, path, dataframe = "rows", pretty = TRUE, auto_unbox = TRUE)
}

# Lists message IDs matching `query`, newest first. Stops at the first ID that
# is already known (Gmail returns newest first, so everything after it was
# fetched before) or after `max_messages` IDs.
gmail_list_ids <- function(query, known_ids = character(), max_messages = Inf) {
  ids <- character()
  page_token <- NULL
  repeat {
    resp <- google_request(paste0(gmail_api, "/messages")) |>
      httr2::req_url_query(q = query, maxResults = 500, pageToken = page_token) |>
      httr2::req_perform() |>
      httr2::resp_body_json()

    page_ids <- vapply(resp$messages %||% list(), function(m) m$id, character(1))
    known <- which(page_ids %in% known_ids)
    if (length(known) > 0) {
      ids <- c(ids, page_ids[seq_len(known[1] - 1)])
      break
    }
    ids <- c(ids, page_ids)

    page_token <- resp$nextPageToken
    if (is.null(page_token) || length(ids) >= max_messages) {
      break
    }
  }
  utils::head(ids, max_messages)
}

# Downloads one message and returns a one-row tibble.
gmail_get_message <- function(id) {
  msg <- google_request(paste0(gmail_api, "/messages/", id)) |>
    httr2::req_url_query(format = "full") |>
    httr2::req_perform() |>
    httr2::resp_body_json()

  payload <- msg$payload %||% list()
  headers <- payload$headers %||% list()
  header <- function(name) {
    for (h in headers) {
      if (tolower(h$name) == tolower(name)) {
        return(h$value)
      }
    }
    ""
  }

  tibble::tibble(
    id = msg$id,
    from = header("From"),
    subject = header("Subject"),
    date = header("Date"),
    body = gmail_message_body(payload)
  )
}

# Returns the plain-text body of a message payload, searching nested MIME
# parts, or the HTML body if there is no plain-text part.
gmail_message_body <- function(payload) {
  find_part <- function(part, mime_type) {
    data <- part$body$data
    if (identical(part$mimeType, mime_type) && !is.null(data)) {
      return(data)
    }
    for (child in part$parts %||% list()) {
      found <- find_part(child, mime_type)
      if (!is.null(found)) {
        return(found)
      }
    }
    NULL
  }

  if (is.null(payload$parts)) {
    return(decode_base64url(payload$body$data))
  }
  data <- find_part(payload, "text/plain") %||% find_part(payload, "text/html")
  decode_base64url(data)
}
