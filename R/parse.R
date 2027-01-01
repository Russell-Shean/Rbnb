#' Extract details from each kind of Airbnb email
#'
#' These functions read one kind of Airbnb email each and return a row per
#' email. Most people only need [build_reservations()], which combines them;
#' use these to inspect the raw details or build something different.
#'
#' * `parse_confirmations()`: new booking confirmations.
#' * `parse_reminders()`: "guest arriving soon" reminders. These repeat the
#'   booking details and reflect any changes made since the booking.
#' * `parse_cancellations()`: cancelled bookings.
#' * `parse_change_requests()`: a guest asking to change dates or the number
#'   of guests.
#' * `parse_confirmed_changes()`: notices that a change was accepted.
#'
#' @inheritParams classify_airbnb_emails
#' @param emails Emails as returned by [fetch_airbnb_emails()], or already
#'   classified by [classify_airbnb_emails()].
#' @returns A tibble with one row per matching email. All include `email_id`
#'   and `received_at`.
#'
#'   `parse_confirmations()` and `parse_reminders()` return `confirmation_code`,
#'   `thread_id` (the Airbnb message thread, which links later emails to the
#'   booking), `room_id`, `listing_title`, `guest_name` (confirmations only),
#'   `guest_first_name`, `checkin_date`, `checkout_date`, `checkin_time`,
#'   `checkout_time` (24-hour `"HH:MM"`), `adults`, `children`, `infants`, and
#'   `guests` (adults plus children), and the payment details described in
#'   [build_reservations()]: `currency`, `guest_paid`, `accommodation`,
#'   `cleaning_fee`, `host_fee`, `adjustments`, and `payout`.
#'
#'   `parse_cancellations()` returns `confirmation_code`.
#'
#'   `parse_change_requests()` returns `guest_name`, `listing_title`,
#'   `original_checkin_date`, `original_checkout_date`,
#'   `requested_checkin_date`, `requested_checkout_date`, `original_guests`,
#'   and `requested_guests`. Fields that aren't part of the request are `NA`.
#'
#'   `parse_confirmed_changes()` returns `thread_id` and `guest_first_name`.
#' @name parse_airbnb_emails
#' @examples
#' \dontrun{
#' emails <- read_email_json("data/airbnb_emails.json")
#' parse_confirmations(emails, tz = "Asia/Taipei")
#' }
NULL

#' @rdname parse_airbnb_emails
#' @export
parse_confirmations <- function(emails, locale = "zh-TW", tz = Sys.timezone()) {
  locale <- as_locale(locale)
  emails <- ensure_classified(emails, locale, tz)
  x <- emails[emails$type == "confirmation", , drop = FALSE]
  out <- parse_stay_details(x, locale, tz)
  out$guest_name <- extract_group(x$subject, locale$confirmation_guest_name)
  out$guest_first_name <- tidy_name(
    extract_group(squish_body(x$body), locale$confirmation_guest_first_name)
  )
  stay_columns(out)
}

#' @rdname parse_airbnb_emails
#' @export
parse_reminders <- function(emails, locale = "zh-TW", tz = Sys.timezone()) {
  locale <- as_locale(locale)
  emails <- ensure_classified(emails, locale, tz)
  x <- emails[emails$type == "reminder", , drop = FALSE]
  out <- parse_stay_details(x, locale, tz)
  out$guest_name <- NA_character_
  out$guest_first_name <- tidy_name(extract_group(x$subject, locale$reminder_guest_first_name))
  stay_columns(out)
}

#' @rdname parse_airbnb_emails
#' @export
parse_cancellations <- function(emails, locale = "zh-TW", tz = Sys.timezone()) {
  locale <- as_locale(locale)
  emails <- ensure_classified(emails, locale, tz)
  x <- emails[emails$type == "cancellation", , drop = FALSE]
  tibble::tibble(
    email_id = x$id,
    received_at = x$received_at,
    confirmation_code = extract_group(x$subject, locale$cancellation_code)
  )
}

#' @rdname parse_airbnb_emails
#' @export
parse_change_requests <- function(emails, locale = "zh-TW", tz = Sys.timezone()) {
  locale <- as_locale(locale)
  emails <- ensure_classified(emails, locale, tz)
  x <- emails[emails$type == "change_request", , drop = FALSE]
  text <- squish_body(x$body)
  reference <- as.Date(x$received_at, tz = tz)

  original <- extract_dates(extract_group(text, locale$change_original_dates), locale)
  requested <- extract_dates(extract_group(text, locale$change_requested_dates), locale)

  tibble::tibble(
    email_id = x$id,
    received_at = x$received_at,
    guest_name = extract_group(x$subject, locale$change_request_guest_name),
    listing_title = change_request_listing(x$body),
    original_checkin_date = date_from_matrix(original, 1, reference),
    original_checkout_date = date_from_matrix(original, 2, reference),
    requested_checkin_date = date_from_matrix(requested, 1, reference),
    requested_checkout_date = date_from_matrix(requested, 2, reference),
    original_guests = as.integer(extract_group(text, locale$change_original_guests)),
    requested_guests = as.integer(extract_group(text, locale$change_requested_guests))
  )
}

#' @rdname parse_airbnb_emails
#' @export
parse_confirmed_changes <- function(emails, locale = "zh-TW", tz = Sys.timezone()) {
  locale <- as_locale(locale)
  emails <- ensure_classified(emails, locale, tz)
  x <- emails[emails$type == "change_accepted", , drop = FALSE]
  tibble::tibble(
    email_id = x$id,
    received_at = x$received_at,
    thread_id = thread_id(x$body),
    guest_first_name = tidy_name(
      extract_group(squish_body(x$body), locale$change_accepted_guest_name)
    )
  )
}

# Shared parsing for confirmation and reminder emails, which have the same
# check-in/check-out and guest sections.
parse_stay_details <- function(x, locale, tz) {
  text <- squish_body(x$body)
  reference <- as.Date(x$received_at, tz = tz)

  stay <- extract_group(text, locale$stay_block)
  dates <- extract_dates(stay, locale)
  times <- extract_times(stay, locale)
  guest_block <- extract_group(text, locale$guest_block)
  count <- function(pattern) {
    n <- as.integer(extract_group(guest_block, pattern))
    ifelse(is.na(n) & !is.na(guest_block), 0L, n)
  }
  adults <- count(locale$adults)
  children <- count(locale$children)

  guest_total <- stringr::str_match(text, locale$guest_total)
  payout_block <- extract_group(text, locale$payout_block)
  amount <- function(pattern) parse_amount(extract_group(payout_block, pattern))
  payout <- amount(locale$payout_total)
  accommodation <- amount(locale$payout_accommodation)
  # No cleaning-fee line means the listing charges no cleaning fee.
  cleaning_fee <- amount(locale$payout_cleaning_fee)
  cleaning_fee[is.na(cleaning_fee) & !is.na(payout)] <- 0
  host_fee <- amount(locale$payout_host_fee)

  code <- extract_group(text, locale$confirmation_code)
  from_link <- stringr::str_extract(x$body, "(?<=/reservations/details/)[A-Z0-9]{8,12}")
  code <- ifelse(is.na(code), from_link, code)

  tibble::tibble(
    email_id = x$id,
    received_at = x$received_at,
    source = x$type,
    confirmation_code = code,
    thread_id = thread_id(x$body),
    room_id = room_id(x$body),
    listing_title = listing_title(x$body),
    checkin_date = date_from_matrix(dates, 1, reference),
    checkout_date = date_from_matrix(dates, 2, reference),
    checkin_time = times[, 1],
    checkout_time = times[, 2],
    adults = adults,
    children = children,
    infants = count(locale$infants),
    guests = adults + children,
    currency = guest_total[, 2],
    guest_paid = parse_amount(guest_total[, 3]),
    accommodation = accommodation,
    cleaning_fee = cleaning_fee,
    host_fee = host_fee,
    adjustments = round(payout - accommodation - cleaning_fee - host_fee, 2),
    payout = payout
  )
}

stay_columns <- function(x) {
  cols <- c(
    "email_id", "received_at", "source", "confirmation_code", "thread_id",
    "room_id", "listing_title", "guest_name", "guest_first_name",
    "checkin_date", "checkout_date", "checkin_time", "checkout_time",
    "adults", "children", "infants", "guests", payment_columns
  )
  x[, cols]
}

payment_columns <- c(
  "currency", "guest_paid", "accommodation", "cleaning_fee", "host_fee",
  "adjustments", "payout"
)

# Message thread ID from links such as /hosting/thread/123 or
# /messaging/thread/123.
thread_id <- function(body) {
  stringr::str_extract(body, "(?<=/(hosting|messaging)/thread/)\\d+")
}

room_id <- function(body) {
  stringr::str_extract(body, "(?<=airbnb\\.[a-z.]{2,10}/rooms/)\\d+")
}

# The listing title is the first text line after the first link to the room.
listing_title <- function(body) {
  vapply(body, function(b) {
    lines <- stringr::str_trim(strsplit(b, "\r?\n")[[1]])
    at <- grep("/rooms/\\d+", lines)[1]
    if (is.na(at)) {
      return(NA_character_)
    }
    rest <- lines[-seq_len(at)]
    rest <- rest[nzchar(rest) & !grepl("^(\\[|<|https?://)", rest)]
    if (length(rest) == 0) NA_character_ else squish_body(rest[1])
  }, character(1), USE.NAMES = FALSE)
}

# Change requests show the listing as "<unit> <middle dot> <title>".
change_request_listing <- function(body) {
  vapply(body, function(b) {
    lines <- stringr::str_trim(strsplit(b, "\r?\n")[[1]])
    hit <- grep("\u00b7", lines, value = TRUE)[1]
    if (is.na(hit)) NA_character_ else squish_body(sub("^.*?\u00b7\\s*", "", hit))
  }, character(1), USE.NAMES = FALSE)
}
