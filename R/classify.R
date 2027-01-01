#' Identify and classify Airbnb emails
#'
#' Keeps only emails sent from an Airbnb address and labels each with a
#' `type` based on its subject line.
#'
#' @param emails A data frame of emails with columns `id`, `from`, `subject`,
#'   `date`, and `body`, as returned by [fetch_airbnb_emails()] or
#'   [read_email_json()].
#' @param locale The language of your Airbnb emails: a code from
#'   [airbnb_locales()] or a list from [airbnb_locale()].
#' @param tz Time zone for `received_at`. Also used to work out the year of
#'   dates that Airbnb writes without one, so it should be the time zone you
#'   receive emails in.
#' @returns The Airbnb emails, with extra columns:
#'   * `received_at`: when the email was sent, as a date-time in `tz`.
#'   * `sender`: the sender's email address.
#'   * `template`: Airbnb's internal name for the email template, when it can
#'     be read from the email's links.
#'   * `type`: one of `"confirmation"`, `"reminder"`, `"cancellation"`,
#'     `"change_request"`, `"change_accepted"`, `"inquiry"`, `"review"`,
#'     `"message"`, or `"other"`.
#' @seealso [build_reservations()], which calls this for you.
#' @export
#' @examples
#' emails <- data.frame(
#'   id = c("1", "2"),
#'   from = c("Airbnb <automated@airbnb.com>", "A friend <friend@example.com>"),
#'   subject = c("預訂已確認 - Ann於3月10日抵達", "Lunch?"),
#'   date = "Tue, 05 Jan 2027 03:00:00 +0000 (UTC)",
#'   body = ""
#' )
#' classify_airbnb_emails(emails, tz = "Asia/Taipei")
classify_airbnb_emails <- function(emails, locale = "zh-TW", tz = Sys.timezone()) {
  locale <- as_locale(locale)
  check_emails(emails)

  sender <- tolower(stringr::str_extract(emails$from, "[^<\\s]+@[^>\\s]+"))
  emails <- emails[!is.na(sender) & grepl("@([a-z0-9-]+\\.)*airbnb\\.com$", sender), , drop = FALSE]
  sender <- tolower(stringr::str_extract(emails$from, "[^<\\s]+@[^>\\s]+"))

  received_at <- parse_email_date(emails$date)
  attr(received_at, "tzone") <- tz

  template <- email_template(emails$body)

  type <- rep("other", nrow(emails))
  # The first matching pattern wins.
  for (name in names(locale$subject)) {
    hit <- type == "other" & grepl(locale$subject[[name]], emails$subject, perl = TRUE)
    type[hit] <- name
  }
  is_message <- type == "other" & grepl("messaging|MESSAGING", template %|% "")
  type[is_message] <- "message"

  out <- tibble::as_tibble(emails)
  out$received_at <- received_at
  out$sender <- sender
  out$template <- template
  out$type <- type
  out
}

# Airbnb's links carry a base64 "c" parameter naming the email template, e.g.
# "booking/host/ReservationHostConfirmationTemplate". The decoded value often
# has trailing junk bytes, so only the leading name is kept.
email_template <- function(body) {
  encoded <- stringr::str_extract(body, "(?<=c=\\.pi80\\.pk)[A-Za-z0-9+/=_-]+")
  vapply(encoded, function(x) {
    if (is.na(x)) {
      return(NA_character_)
    }
    decoded <- tryCatch(
      rawToChar(base64enc::base64decode(chartr("-_", "+/", x)), multiple = TRUE),
      error = function(e) character()
    )
    name <- stringr::str_extract(paste(decoded, collapse = ""), "^[A-Za-z0-9_/]+")
    if (is.na(name) || !nzchar(name)) NA_character_ else name
  }, character(1), USE.NAMES = FALSE)
}

`%|%` <- function(x, y) ifelse(is.na(x), y, x)

check_emails <- function(emails, call = rlang::caller_env()) {
  if (!is.data.frame(emails)) {
    cli::cli_abort("{.arg emails} must be a data frame.", call = call)
  }
  missing <- setdiff(c("id", "from", "subject", "date", "body"), names(emails))
  if (length(missing) > 0) {
    cli::cli_abort("{.arg emails} is missing column{?s} {.field {missing}}.", call = call)
  }
}

# Classifies emails unless that has already been done.
ensure_classified <- function(emails, locale, tz) {
  if (all(c("type", "received_at") %in% names(emails))) {
    return(emails)
  }
  classify_airbnb_emails(emails, locale = locale, tz = tz)
}
