#' Plan key card drop-offs for arriving guests
#'
#' Each arriving guest needs their key card left for them. If the previous
#' guest in the same unit checks out shortly before (within `lead_days`), the
#' card is dropped off on that checkout day, when the unit is cleaned.
#' Otherwise it is dropped off the day before check-in.
#'
#' @param reservations A reservations table from [build_reservations()].
#' @param lead_days The longest gap, in days, between the previous checkout
#'   and the next check-in for the card to be dropped off at checkout.
#' @returns A tibble with one row per reservation: `drop_date`, `unit`,
#'   `confirmation_code`, `guest_first_name`, `checkin_date`,
#'   `previous_checkout_date` (`NA` if no earlier stay in the unit), and
#'   `timing` (`"at_checkout"` or `"day_before"`).
#' @export
#' @examples
#' reservations <- data.frame(
#'   confirmation_code = c("HM1", "HM2", "HM3"),
#'   unit = "1A",
#'   guest_first_name = c("Ann", "Ben", "Cat"),
#'   checkin_date = as.Date(c("2027-03-01", "2027-03-05", "2027-03-20")),
#'   checkout_date = as.Date(c("2027-03-05", "2027-03-08", "2027-03-22"))
#' )
#' keycard_drops(reservations)
keycard_drops <- function(reservations, lead_days = 3) {
  check_reservations(reservations, c(
    "confirmation_code", "unit", "guest_first_name", "checkin_date", "checkout_date"
  ))
  reservations <- active_reservations(reservations)

  previous <- vapply(seq_len(nrow(reservations)), function(i) {
    earlier <- reservations$unit %in% reservations$unit[i] &
      reservations$checkout_date <= reservations$checkin_date[i] &
      reservations$confirmation_code != reservations$confirmation_code[i]
    if (any(earlier)) max(reservations$checkout_date[earlier]) else NA_real_
  }, numeric(1))
  previous <- as.Date(previous, origin = "1970-01-01")

  gap <- as.integer(reservations$checkin_date - previous)
  at_checkout <- !is.na(gap) & gap <= lead_days
  out <- tibble::tibble(
    drop_date = as.Date(ifelse(at_checkout, previous, reservations$checkin_date - 1),
                        origin = "1970-01-01"),
    unit = reservations$unit,
    confirmation_code = reservations$confirmation_code,
    guest_first_name = reservations$guest_first_name,
    checkin_date = reservations$checkin_date,
    previous_checkout_date = previous,
    timing = ifelse(at_checkout, "at_checkout", "day_before")
  )
  out[order(out$drop_date, out$unit), ]
}

#' Build a cleaning schedule
#'
#' Lists, for each day, the checkouts (with when to clean and who arrives
#' next), check-ins, and key card drop-offs. The result is a tidy table; use
#' [format_schedule()] to turn it into a text schedule to send to cleaners.
#'
#' A unit should be cleaned "immediately" after a checkout if the next guest
#' arrives the same day, and "anytime" otherwise.
#'
#' @inheritParams keycard_drops
#' @param dates The dates to include, e.g. from [month_dates()] or
#'   [next_n_days()].
#' @returns A tibble with one row per event, sorted by date and unit:
#'   * `date`, `unit`, `event` (`"checkout"`, `"checkin"`, or
#'     `"keycard_drop"`), `confirmation_code`, `guest_first_name`, `guests`,
#'     and `time`.
#'   * For checkouts: `clean` (`"immediately"` or `"anytime"`) and the next
#'     arrival in the unit: `next_confirmation_code`, `next_checkin_date`,
#'     `next_guest_first_name`, `next_guests`, and `next_checkin_time`.
#'   * For key card drops: `timing`, as in [keycard_drops()], and the
#'     arriving guest's details.
#' @seealso [format_schedule()], [write_schedule()]
#' @export
#' @examples
#' reservations <- data.frame(
#'   confirmation_code = c("HM1", "HM2"),
#'   status = "confirmed",
#'   unit = "1A",
#'   guest_first_name = c("Ann", "Ben"),
#'   guests = c(2L, 3L),
#'   checkin_date = as.Date(c("2027-03-01", "2027-03-05")),
#'   checkout_date = as.Date(c("2027-03-05", "2027-03-08")),
#'   checkin_time = "16:00",
#'   checkout_time = "11:00"
#' )
#' schedule <- cleaning_schedule(reservations, as.Date("2027-03-04") + 0:2)
#' schedule
#' cat(format_schedule(schedule, key_location = "the lobby safe"), sep = "\n")
cleaning_schedule <- function(reservations, dates, lead_days = 3) {
  check_reservations(reservations, c(
    "confirmation_code", "unit", "guest_first_name", "guests", "checkin_date",
    "checkout_date", "checkin_time", "checkout_time"
  ))
  reservations <- active_reservations(reservations)
  dates <- as.Date(dates)
  warn_overlaps(reservations, dates)
  by_checkin <- reservations[order(reservations$checkin_date), , drop = FALSE]

  # Checkouts, each with the next arrival in the same unit.
  out_rows <- reservations[reservations$checkout_date %in% dates, , drop = FALSE]
  nxt <- lapply(seq_len(nrow(out_rows)), function(i) {
    later <- by_checkin[
      by_checkin$unit %in% out_rows$unit[i] &
        by_checkin$checkin_date >= out_rows$checkout_date[i] &
        by_checkin$confirmation_code != out_rows$confirmation_code[i],
      ,
      drop = FALSE
    ]
    later[1, , drop = FALSE]
  })
  nxt <- do.call(rbind, c(list(by_checkin[0, , drop = FALSE]), nxt))
  checkouts <- tibble::tibble(
    date = out_rows$checkout_date,
    unit = out_rows$unit,
    event = rep("checkout", nrow(out_rows)),
    confirmation_code = out_rows$confirmation_code,
    guest_first_name = out_rows$guest_first_name,
    guests = out_rows$guests,
    time = out_rows$checkout_time,
    clean = ifelse(!is.na(nxt$checkin_date) & nxt$checkin_date == out_rows$checkout_date,
                   "immediately", "anytime"),
    next_confirmation_code = nxt$confirmation_code,
    next_checkin_date = nxt$checkin_date,
    next_guest_first_name = nxt$guest_first_name,
    next_guests = nxt$guests,
    next_checkin_time = nxt$checkin_time
  )

  in_rows <- reservations[reservations$checkin_date %in% dates, , drop = FALSE]
  checkins <- tibble::tibble(
    date = in_rows$checkin_date,
    unit = in_rows$unit,
    event = rep("checkin", nrow(in_rows)),
    confirmation_code = in_rows$confirmation_code,
    guest_first_name = in_rows$guest_first_name,
    guests = in_rows$guests,
    time = in_rows$checkin_time
  )

  drops <- keycard_drops(reservations, lead_days)
  drops <- drops[drops$drop_date %in% dates, , drop = FALSE]
  arriving <- reservations[match(drops$confirmation_code, reservations$confirmation_code), ]
  keycards <- tibble::tibble(
    date = drops$drop_date,
    unit = drops$unit,
    event = rep("keycard_drop", nrow(drops)),
    confirmation_code = drops$confirmation_code,
    guest_first_name = drops$guest_first_name,
    guests = arriving$guests,
    time = arriving$checkin_time,
    timing = drops$timing,
    next_checkin_date = drops$checkin_date
  )

  schedule <- dplyr::bind_rows(checkouts, checkins, keycards)
  event_order <- match(schedule$event, c("checkout", "checkin", "keycard_drop"))
  schedule[order(schedule$date, schedule$unit, event_order), ]
}

#' Format a cleaning schedule as text
#'
#' `format_schedule()` turns a [cleaning_schedule()] into the plain-text daily
#' schedule sent to cleaners. `write_schedule()` writes it to a file.
#'
#' For each day, the text lists every unit with a checkout (when to clean, the
#' next arrival, and any key card to drop off while there), then check-ins
#' not already listed under a same-day checkout, then key cards to drop off
#' the day before an arrival. Every date in the schedule gets a heading, even
#' days with nothing on, so the text can serve as a calendar.
#'
#' @param schedule A schedule from [cleaning_schedule()].
#' @param dates The dates to include headings for. Defaults to every date
#'   from the first to the last event.
#' @param key_location Optional text added to key card lines saying where to
#'   leave the card, such as a room number.
#' @returns `format_schedule()` returns a character vector of lines.
#'   `write_schedule()` returns `path`, invisibly.
#' @export
#' @examples
#' # See ?cleaning_schedule
format_schedule <- function(schedule, dates = NULL, key_location = NULL) {
  if (is.null(dates)) {
    dates <- if (nrow(schedule) == 0) as.Date(character()) else
      seq(min(schedule$date), max(schedule$date), by = "day")
  }
  key <- if (is.null(key_location)) "" else paste0(" ", key_location)
  name_guests <- function(name, guests) paste0(name, "(", guests, ")")

  lines <- character()
  for (d in as.list(as.Date(dates))) {
    day <- schedule[schedule$date == d, , drop = FALSE]
    lines <- c(lines, format(d, "%m-%d"))

    checkouts <- day[day$event == "checkout", , drop = FALSE]
    drops <- day[day$event == "keycard_drop", , drop = FALSE]
    shown_drops <- character()
    for (i in seq_len(nrow(checkouts))) {
      co <- checkouts[i, ]
      lines <- c(lines,
        paste0("(", co$unit, ")"),
        paste0("Check out: ", co$guest_first_name, " ", co$time, " Clean ",
               if (co$clean == "immediately") "immediately" else "anytime of day")
      )
      if (!is.na(co$next_confirmation_code)) {
        lines <- c(lines, paste0(
          "Check in: ", format(co$next_checkin_date), " ",
          name_guests(co$next_guest_first_name, co$next_guests), " ", co$next_checkin_time
        ))
        drop <- drops$confirmation_code == co$next_confirmation_code &
          drops$timing == "at_checkout"
        if (any(drop)) {
          lines <- c(lines, paste0(
            "Drop Keycard : (", co$unit, ") ", co$next_guest_first_name, key
          ))
          shown_drops <- c(shown_drops, co$next_confirmation_code)
        }
      }
    }
    if (nrow(checkouts) > 0) lines <- c(lines, "")

    # Check-ins not already shown under a same-day checkout in the unit.
    checkins <- day[day$event == "checkin" &
                      !day$confirmation_code %in% checkouts$next_confirmation_code, , drop = FALSE]
    for (i in seq_len(nrow(checkins))) {
      ci <- checkins[i, ]
      lines <- c(lines,
        paste0("(", ci$unit, ")"),
        paste0("Check in: ", name_guests(ci$guest_first_name, ci$guests), "  ", ci$time)
      )
    }
    if (nrow(checkins) > 0) lines <- c(lines, "")

    remaining <- drops[!drops$confirmation_code %in% shown_drops, , drop = FALSE]
    for (timing in c("day_before", "at_checkout")) {
      these <- remaining[remaining$timing == timing, , drop = FALSE]
      if (nrow(these) == 0) next
      heading <- if (timing == "day_before") "DAY BEFORE KEY DROPS:" else "KEY DROPS:"
      lines <- c(lines, heading, paste0(
        "Drop Keycard : (", these$unit, ") ", these$guest_first_name, key
      ), "")
    }
    lines <- c(lines, "")
  }
  lines
}

#' @rdname format_schedule
#' @param path File to write.
#' @param ... Passed on to `format_schedule()`.
#' @export
write_schedule <- function(schedule, path, ...) {
  writeLines(format_schedule(schedule, ...), path, useBytes = TRUE)
  invisible(path)
}

#' Find last-minute bookings arriving today
#'
#' Finds guests who booked on the same day they check in, so a cleaner or
#' host can be alerted to get the unit ready. `format_same_day_message()`
#' turns them into an alert message.
#'
#' @inheritParams keycard_drops
#' @param date The check-in date to look for. Defaults to today.
#' @param tz Time zone used to decide which day a booking was made.
#' @returns `same_day_checkins()` returns the matching rows of
#'   `reservations`. `format_same_day_message()` returns a single string, or
#'   `NULL` if there are no same-day check-ins (so you can skip sending).
#' @export
#' @examples
#' reservations <- data.frame(
#'   confirmation_code = c("HM1", "HM2"),
#'   status = "confirmed",
#'   unit = c("1A", "2B"),
#'   guest_first_name = c("Ann", "Ben"),
#'   guests = c(2L, 1L),
#'   checkin_date = as.Date("2027-03-01"),
#'   checkin_time = c("16:00", "18:30"),
#'   booked_at = as.POSIXct(c("2027-03-01 09:00", "2027-02-01 09:00"), tz = "UTC")
#' )
#' today <- same_day_checkins(reservations, as.Date("2027-03-01"), tz = "UTC")
#' today
#' cat(format_same_day_message(today))
same_day_checkins <- function(reservations, date = Sys.Date(), tz = Sys.timezone()) {
  check_reservations(reservations, c("checkin_date", "booked_at"))
  reservations <- active_reservations(reservations)
  date <- as.Date(date)
  booked_on <- as.Date(reservations$booked_at, tz = tz)
  hit <- reservations$checkin_date %in% date & booked_on %in% date
  reservations[hit, , drop = FALSE]
}

#' @rdname same_day_checkins
#' @param checkins Rows returned by `same_day_checkins()`.
#' @param heading First line of the message.
#' @export
format_same_day_message <- function(checkins,
                                    heading = "TODAY THERE ARE SAME DAY CHECKINS") {
  if (nrow(checkins) == 0) {
    return(NULL)
  }
  checkins <- checkins[order(checkins$checkin_time, checkins$unit), , drop = FALSE]
  body <- paste0(
    "(", checkins$unit, ")\n",
    checkins$guest_first_name, " (", checkins$guests, ") ",
    format_12h(checkins$checkin_time)
  )
  paste0(heading, "\n", paste(body, collapse = "\n"), "\n")
}

#' Dates in this month, next month, or the coming days
#'
#' Helpers for choosing the `dates` of a [cleaning_schedule()].
#'
#' @param which `"this"` or `"next"` month.
#' @param today The reference date.
#' @param n Number of days.
#' @returns A vector of dates.
#' @export
#' @examples
#' month_dates("next", today = as.Date("2027-12-15"))
#' next_n_days(3, today = as.Date("2027-12-30"))
month_dates <- function(which = c("this", "next"), today = Sys.Date()) {
  which <- rlang::arg_match(which)
  first <- as.Date(format(as.Date(today), "%Y-%m-01"))
  if (which == "next") {
    first <- as.Date(format(first + 31, "%Y-%m-01"))
  }
  last <- as.Date(format(first + 31, "%Y-%m-01")) - 1
  seq(first, last, by = "day")
}

#' @rdname month_dates
#' @export
next_n_days <- function(n, today = Sys.Date()) {
  seq(as.Date(today), by = "day", length.out = n)
}

# "16:00" -> "4pm", "18:30" -> "6:30pm", "00:00" -> "12am".
format_12h <- function(x) {
  hour <- as.integer(substr(x, 1, 2))
  minute <- substr(x, 4, 5)
  suffix <- ifelse(hour < 12, "am", "pm")
  h12 <- ifelse(hour %% 12 == 0, 12L, hour %% 12)
  out <- ifelse(minute == "00", paste0(h12, suffix), paste0(h12, ":", minute, suffix))
  ifelse(is.na(hour), NA_character_, out)
}

warn_overlaps <- function(reservations, dates) {
  overlaps <- find_overlaps(reservations)
  in_window <- overlaps$other_checkin_date <= max(dates) &
    pmin(overlaps$checkout_date, overlaps$other_checkout_date) > min(dates)
  overlaps <- overlaps[in_window, , drop = FALSE]
  if (nrow(overlaps) > 0) {
    pairs <- paste0(overlaps$unit, ": ", overlaps$confirmation_code, " & ",
                    overlaps$other_confirmation_code)
    cli::cli_warn(c(
      paste(
        "{nrow(overlaps)} pair{?s} of reservations overlap in the same unit;",
        "the schedule may be wrong."
      ),
      stats::setNames(pairs, rep("*", length(pairs))),
      "i" = "This usually means a change the emails don't describe. Check these in the Airbnb app."
    ))
  }
}

check_reservations <- function(reservations, columns, call = rlang::caller_env()) {
  if (!is.data.frame(reservations)) {
    cli::cli_abort("{.arg reservations} must be a data frame.", call = call)
  }
  missing <- setdiff(columns, names(reservations))
  if (length(missing) > 0) {
    cli::cli_abort(c(
      "{.arg reservations} is missing column{?s} {.field {missing}}.",
      "i" = "Use the output of {.fn build_reservations}."
    ), call = call)
  }
}

# Drops cancelled bookings if the table has a status column.
active_reservations <- function(reservations) {
  if ("status" %in% names(reservations)) {
    reservations <- reservations[reservations$status %in% "confirmed", , drop = FALSE]
  }
  reservations
}
