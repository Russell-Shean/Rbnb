#' Email language rules for parsing Airbnb emails
#'
#' Airbnb writes its emails in the language of your account, so the text
#' patterns Rbnb uses to read them depend on that language. A locale bundles
#' those patterns. Rbnb currently ships rules for Traditional Chinese
#' (`"zh-TW"`).
#'
#' To support another language, start from `airbnb_locale("zh-TW")`, replace
#' each pattern with the equivalent for your emails, and pass the resulting
#' list as the `locale` argument of [classify_airbnb_emails()] or
#' [build_reservations()]. The built-in rules are JSON files in the package's
#' `locales` folder (`system.file("locales", package = "Rbnb")`); contributions
#' of new ones are welcome.
#'
#' @param code A locale code. See `airbnb_locales()` for the available codes.
#' @returns `airbnb_locale()` returns a list of regular expressions:
#'   * `subject`: named patterns matched against subject lines to assign each
#'     email a `type`.
#'   * Body patterns such as `stay_block` (the check-in/check-out section),
#'     `date`, `time`, and `adults`. Patterns with capture groups return the
#'     first group.
#'   * `time_periods`: maps the words that precede a 12-hour time to `"am"`,
#'     `"pm"`, `"noon"`, or `"midnight"`.
#'
#'   `airbnb_locales()` returns a character vector of locale codes.
#' @export
#' @examples
#' zh <- airbnb_locale("zh-TW")
#' zh$subject
airbnb_locale <- function(code = "zh-TW") {
  code <- rlang::arg_match(code, airbnb_locales())
  read_locale(code)
}

#' @rdname airbnb_locale
#' @export
airbnb_locales <- function() {
  files <- list.files(system.file("locales", package = "Rbnb"), pattern = "\\.json$")
  sub("\\.json$", "", files)
}

# Locale rules live in inst/locales/<code>.json so that new languages can be
# added as data. They are read once per session and cached.
locale_cache <- new.env(parent = emptyenv())

read_locale <- function(code) {
  if (is.null(locale_cache[[code]])) {
    path <- system.file("locales", paste0(code, ".json"), package = "Rbnb")
    loc <- jsonlite::fromJSON(path, simplifyVector = TRUE)
    loc$subject <- unlist(loc$subject)
    loc$time_periods <- unlist(loc$time_periods)
    locale_cache[[code]] <- loc
  }
  locale_cache[[code]]
}

# Returns a validated locale list from a code or a list.
as_locale <- function(locale, call = rlang::caller_env()) {
  if (is.character(locale)) {
    return(airbnb_locale(locale))
  }
  if (!is.list(locale)) {
    cli::cli_abort(
      "{.arg locale} must be a locale code or a list from {.fn airbnb_locale}.",
      call = call
    )
  }
  missing <- setdiff(names(read_locale("zh-TW")), names(locale))
  if (length(missing) > 0) {
    cli::cli_abort(
      "{.arg locale} is missing pattern{?s} {.field {missing}}.",
      call = call
    )
  }
  locale
}
