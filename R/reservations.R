#' Build a table of reservations from Airbnb emails
#'
#' Combines booking confirmations, arrival reminders, cancellations, and
#' accepted changes into one row per reservation, with the latest known dates,
#' times, and guest counts.
#'
#' How the pieces fit together:
#'
#' 1. Every confirmation and reminder email is read. For each confirmation
#'    code, the most recent email wins; details missing from it (for example,
#'    reminders don't include the guest's full name) are filled in from
#'    earlier emails.
#' 2. Cancelled reservations are dropped (or kept and marked, with
#'    `include_cancelled = TRUE`).
#' 3. Accepted changes are applied. An "accepted" email is linked to its
#'    reservation through the Airbnb message thread, and to the guest's change
#'    request through the reservation's original dates. A change is applied
#'    only if it is newer than the latest confirmation or reminder, since
#'    later reminders already include it. Changes proposed by the host have
#'    no request email, so they can't be applied; those reservations are
#'    flagged in `unresolved_change`. [find_overlaps()] can help spot them.
#'
#' @inheritParams classify_airbnb_emails
#' @param emails Emails as returned by [fetch_airbnb_emails()] or
#'   [read_email_json()].
#' @param listings Optional data frame with columns `room_id` and `unit`,
#'   giving each Airbnb listing your own name for it (such as a room number).
#'   Use [airbnb_listings()] to find your room IDs. Listings not in the table
#'   use their most recent Airbnb title as the unit.
#' @param include_cancelled If `TRUE`, keep cancelled reservations, marked in
#'   the `status` column.
#' @returns A tibble with one row per reservation, sorted by check-in date:
#'   `confirmation_code`, `status`, `unit`, `room_id`, `listing_title`,
#'   `guest_name`, `guest_first_name`, `checkin_date`, `checkout_date`,
#'   `checkin_time`, `checkout_time`, `nights`, `adults`, `children`,
#'   `infants`, `guests`, `thread_id`, `changed` (whether an accepted change
#'   was applied), `unresolved_change` (whether a change was accepted that
#'   the emails don't describe, typically one the host proposed; check these
#'   in the Airbnb app), `booked_at` (when the first email about the booking
#'   arrived, normally the confirmation), `updated_at` (when the latest details
#'   were received), and `source` (which kind of email they came from).
#'
#'   Payment details, from the host payout section of the latest email:
#'   * `currency`: the currency code, e.g. `"TWD"`.
#'   * `guest_paid`: the total the guest paid.
#'   * `accommodation`: the nightly rate total before fees.
#'   * `cleaning_fee`: the cleaning fee paid to the host.
#'   * `host_fee`: Airbnb's host service fee (negative).
#'   * `adjustments`: discounts and price adjustments (usually negative), so
#'     that `accommodation + cleaning_fee + host_fee + adjustments == payout`.
#'   * `payout`: what the host receives.
#'
#'   If an accepted change is newer than the latest confirmation or reminder
#'   (`source == "change_accepted"`), the payment details predate the change.
#'   Use [summarise_payouts()] to total payouts per unit and month.
#' @seealso [parse_airbnb_emails] for the individual email parsers.
#' @export
#' @examples
#' \dontrun{
#' emails <- fetch_airbnb_emails(cache = "data/airbnb_emails.json")
#' listings <- data.frame(
#'   room_id = c("1000000000000000001", "1000000000000000002"),
#'   unit = c("Room 1A", "Room 2B")
#' )
#' build_reservations(emails, listings = listings, tz = "Asia/Taipei")
#' }
build_reservations <- function(emails,
                               listings = NULL,
                               locale = "zh-TW",
                               tz = Sys.timezone(),
                               include_cancelled = FALSE) {
  locale <- as_locale(locale)
  emails <- ensure_classified(emails, locale, tz)

  stays <- dplyr::bind_rows(
    parse_confirmations(emails, locale, tz),
    parse_reminders(emails, locale, tz)
  )
  stays <- stays[!is.na(stays$confirmation_code), , drop = FALSE]

  reservations <- latest_details(stays)
  reservations$changed <- FALSE
  reservations$unresolved_change <- FALSE
  reservations <- apply_changes(
    reservations,
    stays,
    parse_change_requests(emails, locale, tz),
    parse_confirmed_changes(emails, locale, tz)
  )

  cancelled <- parse_cancellations(emails, locale, tz)$confirmation_code
  reservations$status <- ifelse(
    reservations$confirmation_code %in% cancelled, "cancelled", "confirmed"
  )
  if (!include_cancelled) {
    reservations <- reservations[reservations$status == "confirmed", , drop = FALSE]
  }

  reservations$unit <- unit_names(reservations, listings)
  reservations$nights <- as.integer(reservations$checkout_date - reservations$checkin_date)

  reservations <- reservations[order(reservations$checkin_date, reservations$unit), , drop = FALSE]
  reservations[, c(
    "confirmation_code", "status", "unit", "room_id", "listing_title",
    "guest_name", "guest_first_name", "checkin_date", "checkout_date",
    "checkin_time", "checkout_time", "nights", "adults", "children",
    "infants", "guests", payment_columns, "thread_id", "changed",
    "unresolved_change", "booked_at", "updated_at", "source"
  )]
}

#' List the Airbnb listings that appear in your emails
#'
#' Finds each listing (room) mentioned in booking confirmations and
#' reminders, to help you build the `listings` table for
#' [build_reservations()].
#'
#' @inheritParams build_reservations
#' @returns A tibble with one row per listing: `room_id`, `listing_title`
#'   (the most recent title, since hosts can rename listings), `reservations`
#'   (the number of distinct bookings), and `last_seen`.
#' @export
#' @examples
#' \dontrun{
#' emails <- read_email_json("data/airbnb_emails.json")
#' airbnb_listings(emails)
#' }
airbnb_listings <- function(emails, locale = "zh-TW", tz = Sys.timezone()) {
  locale <- as_locale(locale)
  emails <- ensure_classified(emails, locale, tz)
  stays <- dplyr::bind_rows(
    parse_confirmations(emails, locale, tz),
    parse_reminders(emails, locale, tz)
  )
  stays <- stays[!is.na(stays$room_id), , drop = FALSE]
  stays <- stays[order(stays$received_at, decreasing = TRUE), , drop = FALSE]

  stays |>
    dplyr::group_by(.data$room_id) |>
    dplyr::summarise(
      listing_title = dplyr::first(stats::na.omit(.data$listing_title)) %||% NA_character_,
      reservations = dplyr::n_distinct(.data$confirmation_code, na.rm = TRUE),
      last_seen = max(.data$received_at),
      .groups = "drop"
    ) |>
    dplyr::arrange(dplyr::desc(.data$last_seen))
}

# One row per confirmation code: values from the most recent email, with gaps
# filled from older emails.
latest_details <- function(stays) {
  stays <- stays[order(stays$received_at, decreasing = TRUE), , drop = FALSE]
  first_known <- function(x) {
    x <- x[!is.na(x)]
    if (length(x) == 0) NA else x[[1]]
  }
  out <- stays |>
    dplyr::group_by(.data$confirmation_code) |>
    dplyr::summarise(
      updated_at = dplyr::first(.data$received_at),
      booked_at = dplyr::last(.data$received_at),
      source = dplyr::first(.data$source),
      dplyr::across(
        dplyr::all_of(c(
          "thread_id", "room_id", "listing_title", "guest_name", "guest_first_name",
          "checkin_date", "checkout_date", "checkin_time", "checkout_time",
          "adults", "children", "infants", "guests", payment_columns
        )),
        first_known
      ),
      .groups = "drop"
    )
  out$checkin_date <- as.Date(out$checkin_date)
  out$checkout_date <- as.Date(out$checkout_date)
  out
}

# Applies accepted changes that are newer than a reservation's latest
# confirmation or reminder.
#
# Each acceptance email is linked to its reservation through the message
# thread. The change itself comes from the guest's most recent earlier change
# request for that reservation: one whose original dates match the
# reservation, or, for requests that only change the number of guests (which
# show no dates), one from the same guest for the same listing.
apply_changes <- function(reservations, stays, requests, accepted) {
  if (nrow(requests) == 0 || nrow(accepted) == 0) {
    return(reservations)
  }

  accepted$confirmation_code <- reservations$confirmation_code[
    match(accepted$thread_id, reservations$thread_id)
  ]
  accepted <- accepted[!is.na(accepted$confirmation_code), , drop = FALSE]
  accepted <- accepted[order(accepted$received_at), , drop = FALSE]
  used <- rep(FALSE, nrow(requests))

  for (i in seq_len(nrow(accepted))) {
    a <- accepted[i, ]
    row <- match(a$confirmation_code, reservations$confirmation_code)
    res <- reservations[row, ]
    history <- stays[stays$confirmation_code == a$confirmation_code, , drop = FALSE]

    same_dates <- paste(requests$original_checkin_date, requests$original_checkout_date) %in%
      paste(c(history$checkin_date, res$checkin_date), c(history$checkout_date, res$checkout_date))
    no_dates <- is.na(requests$original_checkin_date)
    same_guest <- startsWith(
      name_key(requests$guest_name), name_key(res$guest_first_name)
    ) %in% TRUE
    same_listing <- listing_matches(requests$listing_title, res$listing_title)
    candidate <- !used & requests$received_at <= a$received_at &
      (same_dates | (no_dates & same_guest & same_listing))
    if (!any(candidate)) {
      # Usually a change the host proposed: the guest accepted it, but no
      # email says what changed.
      if (a$received_at > reservations$updated_at[row]) {
        reservations$unresolved_change[row] <- TRUE
      }
      next
    }
    pick <- which(candidate)[which.max(requests$received_at[candidate])]
    used[pick] <- TRUE
    r <- requests[pick, ]

    if (a$received_at <= reservations$updated_at[row]) {
      # A later confirmation or reminder already reflects this change.
      next
    }
    if (!is.na(r$requested_checkin_date)) {
      reservations$checkin_date[row] <- r$requested_checkin_date
      reservations$checkout_date[row] <- r$requested_checkout_date
    }
    if (!is.na(r$requested_guests)) {
      reservations$guests[row] <- r$requested_guests
    }
    reservations$changed[row] <- TRUE
    reservations$unresolved_change[row] <- FALSE
    reservations$updated_at[row] <- a$received_at
    reservations$source[row] <- "change_accepted"
  }
  reservations
}

# Whether listing titles match loosely: hosts rename listings and Airbnb
# changes their case, so compare normalised prefixes. Missing titles match.
listing_matches <- function(titles, title) {
  if (is.na(title)) {
    return(rep(TRUE, length(titles)))
  }
  a <- substr(name_key(titles), 1, 12)
  b <- substr(name_key(title), 1, 12)
  is.na(titles) | startsWith(a, b) | startsWith(b, a)
}

# Units come from `listings` where given; otherwise each room's most recent
# listing title, so renaming a listing doesn't split it into two units.
unit_names <- function(reservations, listings) {
  latest <- order(reservations$updated_at, decreasing = TRUE)
  titles <- reservations$listing_title[latest]
  rooms <- reservations$room_id[latest]
  keep <- !is.na(titles) & !duplicated(rooms)
  unit <- titles[keep][match(reservations$room_id, rooms[keep])]
  unit <- ifelse(is.na(unit), reservations$listing_title, unit)
  if (is.null(listings)) {
    return(unit)
  }
  if (!is.data.frame(listings) || !all(c("room_id", "unit") %in% names(listings))) {
    cli::cli_abort(
      "{.arg listings} must be a data frame with columns {.field room_id} and {.field unit}."
    )
  }
  mapped <- as.character(listings$unit)[match(reservations$room_id, as.character(listings$room_id))]
  ifelse(is.na(mapped), unit, mapped)
}

#' Find reservations that overlap in the same unit
#'
#' Two confirmed bookings can't really occupy the same unit on the same
#' night, so an overlap usually means a change the emails don't describe,
#' such as a guest leaving early after a change the host proposed. Check
#' these in the Airbnb app.
#'
#' @param reservations A reservations table from [build_reservations()].
#' @returns A tibble with one row per overlapping pair: `unit`, the earlier
#'   booking's `confirmation_code`, `checkin_date`, and `checkout_date`, the
#'   later booking's `other_confirmation_code`, `other_checkin_date`, and
#'   `other_checkout_date`, and `nights_overlapping`.
#' @export
#' @examples
#' reservations <- data.frame(
#'   confirmation_code = c("HM1", "HM2"),
#'   unit = "1A",
#'   checkin_date = as.Date(c("2027-03-01", "2027-03-04")),
#'   checkout_date = as.Date(c("2027-03-06", "2027-03-08"))
#' )
#' find_overlaps(reservations)
find_overlaps <- function(reservations) {
  check_reservations(reservations, c("confirmation_code", "unit", "checkin_date", "checkout_date"))
  r <- active_reservations(reservations)
  r <- r[order(r$unit, r$checkin_date), c("confirmation_code", "unit", "checkin_date",
                                          "checkout_date")]
  pairs <- dplyr::inner_join(
    r, r, by = "unit", suffix = c("", "_other"), relationship = "many-to-many"
  )
  pairs <- pairs[
    pairs$confirmation_code != pairs$confirmation_code_other &
      (pairs$checkin_date < pairs$checkin_date_other |
         (pairs$checkin_date == pairs$checkin_date_other &
            pairs$confirmation_code < pairs$confirmation_code_other)) &
      pairs$checkin_date_other < pairs$checkout_date,
    ,
    drop = FALSE
  ]
  overlap_end <- pmin(pairs$checkout_date, pairs$checkout_date_other)
  tibble::tibble(
    unit = pairs$unit,
    confirmation_code = pairs$confirmation_code,
    checkin_date = pairs$checkin_date,
    checkout_date = pairs$checkout_date,
    other_confirmation_code = pairs$confirmation_code_other,
    other_checkin_date = pairs$checkin_date_other,
    other_checkout_date = pairs$checkout_date_other,
    nights_overlapping = as.integer(overlap_end - pairs$checkin_date_other)
  )
}
