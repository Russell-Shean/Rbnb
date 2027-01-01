#' Total Airbnb payouts per unit and period
#'
#' Sums the payment details of [build_reservations()] by unit and by month
#' (or year) of check-in, so you can track what each property earns.
#'
#' Each reservation counts in full towards the period of its check-in date,
#' which is roughly when Airbnb releases the payout. Stays spanning two months
#' are not split.
#'
#' @param reservations A reservations table from [build_reservations()].
#' @param period How to group dates: `"month"` (`"2027-03"`), `"year"`
#'   (`"2027"`), or `"all"` (one row per unit).
#' @returns A tibble with one row per unit, period, and currency: `unit`,
#'   `period`, `currency`, `reservations`, `nights`, `guest_paid`,
#'   `accommodation`, `cleaning_fee`, `host_fee`, `adjustments`, and `payout`.
#'   Cancelled reservations are left out.
#' @export
#' @examples
#' reservations <- data.frame(
#'   unit = c("1A", "1A", "2B"),
#'   status = "confirmed",
#'   checkin_date = as.Date(c("2027-03-01", "2027-03-20", "2027-04-02")),
#'   nights = c(3L, 2L, 5L),
#'   currency = "TWD",
#'   guest_paid = c(12000, 8000, 20000),
#'   accommodation = c(9000, 6000, 16000),
#'   cleaning_fee = c(1500, 1500, 1500),
#'   host_fee = c(-315, -225, -525),
#'   adjustments = c(0, -300, 0),
#'   payout = c(10185, 6975, 16975)
#' )
#' summarise_payouts(reservations)
#' summarise_payouts(reservations, period = "all")
summarise_payouts <- function(reservations, period = c("month", "year", "all")) {
  period <- rlang::arg_match(period)
  needed <- c("unit", "checkin_date", "nights", "currency", payment_columns[-1])
  missing <- setdiff(needed, names(reservations))
  if (length(missing) > 0) {
    cli::cli_abort(c(
      "{.arg reservations} is missing column{?s} {.field {missing}}.",
      "i" = "Use the output of {.fn build_reservations}."
    ))
  }
  if ("status" %in% names(reservations)) {
    reservations <- reservations[reservations$status %in% "confirmed", , drop = FALSE]
  }

  reservations$period <- switch(
    period,
    month = format(reservations$checkin_date, "%Y-%m"),
    year = format(reservations$checkin_date, "%Y"),
    all = "all"
  )

  reservations |>
    dplyr::group_by(.data$unit, .data$period, .data$currency) |>
    dplyr::summarise(
      reservations = dplyr::n(),
      nights = sum(.data$nights, na.rm = TRUE),
      dplyr::across(
        c("guest_paid", "accommodation", "cleaning_fee", "host_fee", "adjustments", "payout"),
        function(x) sum(x, na.rm = TRUE)
      ),
      .groups = "drop"
    ) |>
    dplyr::arrange(.data$period, .data$unit)
}

#' @rdname summarise_payouts
#' @export
summarize_payouts <- summarise_payouts
