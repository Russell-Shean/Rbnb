# Internal text, date, and time helpers for parsing emails.

# Collapses an email body to one line: removes invisible characters that
# Airbnb inserts (soft hyphens, word joiners, zero-width spaces, combining
# grapheme joiners) and squeezes whitespace.
squish_body <- function(x) {
  x <- stringr::str_remove_all(x, "[\u00ad\u034f\u200b\u200c\u200d\u2060\ufeff]")
  stringr::str_squish(x)
}

# Returns the first capture group of `pattern` in `x` (or the whole match if
# the pattern has no groups), with surrounding whitespace removed. If the
# pattern has several groups, returns the first non-missing one.
extract_group <- function(x, pattern) {
  m <- stringr::str_match(x, pattern)
  out <- if (ncol(m) == 1) {
    m[, 1]
  } else {
    groups <- m[, -1, drop = FALSE]
    apply(groups, 1, function(row) row[!is.na(row)][1] %||% NA_character_)
  }
  stringr::str_trim(as.character(out))
}

# Parses RFC 2822 email dates such as "Sun, 27 Dec 2026 17:34:19 +0000 (UTC)"
# without depending on the system locale's month names.
parse_email_date <- function(x) {
  m <- stringr::str_match(
    x,
    paste0(
      "(\\d{1,2})\\s+([A-Za-z]{3})\\w*\\s+(\\d{4})\\s+",
      "(\\d{1,2}):(\\d{2})(?::(\\d{2}))?\\s*([+-]\\d{4}|GMT|UTC|Z)?"
    )
  )
  month <- match(tolower(m[, 3]), tolower(month.abb))
  sec <- ifelse(is.na(m[, 7]), "00", m[, 7])
  utc <- as.POSIXct(
    sprintf("%s-%02d-%02d %02d:%s:%s", m[, 4], month, as.integer(m[, 2]),
            as.integer(m[, 5]), m[, 6], sec),
    tz = "UTC", format = "%Y-%m-%d %H:%M:%S"
  )
  offset <- m[, 8]
  offset_secs <- ifelse(
    !is.na(offset) & grepl("^[+-]", offset),
    (ifelse(substr(offset, 1, 1) == "-", -1, 1)) *
      (as.integer(substr(offset, 2, 3)) * 3600 + as.integer(substr(offset, 4, 5)) * 60),
    0
  )
  utc - offset_secs
}

# Extracts all dates matching the locale's date pattern. Returns a matrix of
# year (may be NA), month, and day columns for the first `n` matches.
extract_dates <- function(x, locale, n = 2) {
  out <- matrix(NA_integer_, nrow = length(x), ncol = 3 * n)
  all <- stringr::str_match_all(x, locale$date)
  for (i in seq_along(all)) {
    found <- all[[i]]
    for (j in seq_len(min(n, nrow(found)))) {
      out[i, (j - 1) * 3 + 1:3] <- as.integer(found[j, 2:4])
    }
  }
  out
}

# Builds the `which`-th date from a matrix returned by extract_dates().
date_from_matrix <- function(m, which, reference) {
  cols <- (which - 1) * 3 + 1:3
  complete_date(m[, cols[1]], m[, cols[2]], m[, cols[3]], reference)
}

# Builds dates from year/month/day. When the year is missing, uses the year of
# `reference` and moves the date a year forward if it would fall before it
# (e.g. an email sent on 30 Dec about a stay on 3 Jan).
complete_date <- function(year, month, day, reference) {
  ref_year <- as.integer(format(reference, "%Y"))
  use_year <- ifelse(is.na(year), ref_year, year)
  out <- as.Date(sprintf("%04d-%02d-%02d", use_year, month, day), format = "%Y-%m-%d")
  roll <- is.na(year) & !is.na(out) & out < reference
  out[roll] <- as.Date(sprintf("%04d-%02d-%02d", use_year[roll] + 1L, month[roll], day[roll]),
                       format = "%Y-%m-%d")
  out
}

# Extracts the first `n` 12-hour times (with a locale-specific period word
# such as "pm") and converts them to 24-hour "HH:MM" strings.
extract_times <- function(x, locale, n = 2) {
  out <- matrix(NA_character_, nrow = length(x), ncol = n)
  all <- stringr::str_match_all(x, locale$time)
  for (i in seq_along(all)) {
    found <- all[[i]]
    for (j in seq_len(min(n, nrow(found)))) {
      out[i, j] <- to_24h(found[j, 2], found[j, 3], found[j, 4], locale)
    }
  }
  out
}

to_24h <- function(period_word, hour, minute, locale) {
  period <- unname(locale$time_periods[period_word])
  hour <- as.integer(hour)
  hour <- switch(
    period %||% "unknown",
    am = hour %% 12,
    midnight = hour %% 12,
    pm = hour %% 12 + 12,
    noon = if (hour == 12) 12 else hour %% 12 + 12,
    hour
  )
  sprintf("%02d:%s", hour, minute)
}

# Converts amounts such as "$17,956.25" or "-$3,293.75" to numbers. Currency
# symbols (which may contain dots) are ignored; only the trailing number and
# a leading minus sign count.
parse_amount <- function(x) {
  number <- stringr::str_extract(x, "[0-9][0-9,]*(\\.[0-9]+)?$")
  value <- as.numeric(gsub(",", "", number))
  ifelse(grepl("^\\s*-", x), -value, value)
}

# Title-cases names that Airbnb wrote entirely in upper case (e.g. "ANNA-MARIE").
tidy_name <- function(x) {
  upper <- !is.na(x) & grepl("[A-Z]", x) & x == toupper(x)
  x[upper] <- stringr::str_to_title(x[upper])
  x
}

# Normalises a name or title for loose comparison.
name_key <- function(x) {
  tolower(stringr::str_remove_all(x, "[\\s[:punct:]]"))
}
