#' Work out what to pay cleaners
#'
#' Lists each payment owed for cleaning and key card drop-offs: one cleaning
#' per checkout (paid on the checkout date) and one key card drop-off per
#' arriving guest (paid on the drop-off date from [keycard_drops()]).
#'
#' @inheritParams keycard_drops
#' @param cleaning_fee The fee per cleaning. Either a single number, or a data
#'   frame of fees that change over time, with columns `from` (the first
#'   checkout date the fee applies to) and `fee`. Add a `unit` column to set
#'   fees per unit; rows with a missing `unit` apply to every unit.
#' @param keycard_fee The fee per key card drop-off, in the same forms as
#'   `cleaning_fee`.
#' @param dates Optional dates to keep payments for, such as
#'   `month_dates("this")`.
#' @returns A tibble with one row per payment, sorted by date and unit:
#'   `date`, `unit`, `type` (`"cleaning"` or `"keycard_drop"`),
#'   `confirmation_code`, and `amount`.
#' @seealso [invoice_table()] and [write_invoice_xlsx()] to lay the payments
#'   out as an invoice; [summarise_payouts()] for what the host earns.
#' @export
#' @examples
#' reservations <- data.frame(
#'   confirmation_code = c("HM1", "HM2"),
#'   unit = "1A",
#'   guest_first_name = c("Ann", "Ben"),
#'   checkin_date = as.Date(c("2027-03-01", "2027-03-05")),
#'   checkout_date = as.Date(c("2027-03-05", "2027-03-08"))
#' )
#' payment_schedule(reservations, cleaning_fee = 1200, keycard_fee = 100)
#'
#' # A fee that went up on 1 September 2025:
#' fees <- data.frame(from = as.Date(c("2000-01-01", "2025-09-01")), fee = c(1000, 1200))
#' payment_schedule(reservations, cleaning_fee = fees)
payment_schedule <- function(reservations, cleaning_fee, keycard_fee = 0,
                             lead_days = 3, dates = NULL) {
  check_reservations(reservations, c(
    "confirmation_code", "unit", "guest_first_name", "checkin_date", "checkout_date"
  ))
  reservations <- active_reservations(reservations)

  cleanings <- tibble::tibble(
    date = reservations$checkout_date,
    unit = reservations$unit,
    type = rep("cleaning", nrow(reservations)),
    confirmation_code = reservations$confirmation_code
  )
  cleanings$amount <- fee_for(cleaning_fee, cleanings$date, cleanings$unit, "cleaning_fee")

  drops <- keycard_drops(reservations, lead_days)
  keycards <- tibble::tibble(
    date = drops$drop_date,
    unit = drops$unit,
    type = rep("keycard_drop", nrow(drops)),
    confirmation_code = drops$confirmation_code
  )
  keycards$amount <- fee_for(keycard_fee, keycards$date, keycards$unit, "keycard_fee")

  out <- dplyr::bind_rows(cleanings, keycards)
  if (!is.null(dates)) {
    out <- out[out$date %in% as.Date(dates), , drop = FALSE]
  }
  out[order(out$date, out$unit, out$type), ]
}

#' Lay out cleaning payments as an invoice
#'
#' `invoice_table()` arranges a [payment_schedule()] as one row per day and
#' one column of cleaning fees per unit, followed by the day's key card total
#' and the units whose cards were dropped off. `write_invoice_xlsx()` saves it
#' as a formatted Excel workbook with a totals row.
#'
#' @param payments Payments from [payment_schedule()].
#' @param dates The days to list, one row each, e.g. `month_dates("this")`.
#' @param units The units to give columns to, in order. Defaults to every unit
#'   in `payments`, sorted. Cleaning fees for units not listed are left out.
#' @returns `invoice_table()` returns a tibble with columns `date`, one per
#'   unit, `keycards` (the day's key card total), and `keycard_units`.
#'   `write_invoice_xlsx()` returns `path`, invisibly.
#' @export
#' @examples
#' reservations <- data.frame(
#'   confirmation_code = c("HM1", "HM2", "HM3"),
#'   unit = c("1A", "1A", "2B"),
#'   guest_first_name = c("Ann", "Ben", "Cat"),
#'   checkin_date = as.Date(c("2027-03-01", "2027-03-05", "2027-03-02")),
#'   checkout_date = as.Date(c("2027-03-05", "2027-03-08", "2027-03-05"))
#' )
#' payments <- payment_schedule(reservations, cleaning_fee = 1200, keycard_fee = 100)
#' invoice_table(payments, dates = as.Date("2027-03-01") + 0:7)
#'
#' path <- tempfile(fileext = ".xlsx")
#' write_invoice_xlsx(payments, path, dates = as.Date("2027-03-01") + 0:7)
invoice_table <- function(payments, dates, units = NULL) {
  check_payments(payments)
  dates <- as.Date(dates)
  units <- units %||% sort(unique(payments$unit))
  in_range <- payments[payments$date %in% dates, , drop = FALSE]

  out <- tibble::tibble(date = dates)
  cleaning <- in_range[in_range$type == "cleaning", , drop = FALSE]
  for (u in units) {
    these <- cleaning[cleaning$unit %in% u, , drop = FALSE]
    out[[u]] <- vapply(dates, function(d) sum(these$amount[these$date == d]), numeric(1))
  }

  keycards <- in_range[in_range$type == "keycard_drop", , drop = FALSE]
  out$keycards <- vapply(dates, function(d) sum(keycards$amount[keycards$date == d]), numeric(1))
  out$keycard_units <- vapply(dates, function(d) {
    paste(sort(unique(keycards$unit[keycards$date == d])), collapse = ", ")
  }, character(1))
  out
}

#' @rdname invoice_table
#' @param path The `.xlsx` file to write.
#' @param unit_groups Optional list of character vectors of units. Units in
#'   the same group get one combined total in the totals row, for example
#'   when different owners pay for different units. Units not in any group
#'   are totalled on their own. The unit columns follow the order of the
#'   groups.
#' @param sheet Worksheet name.
#' @export
write_invoice_xlsx <- function(payments, path, dates, unit_groups = NULL, units = NULL,
                               sheet = "Invoice") {
  units <- units %||% sort(unique(payments$unit))
  grouped <- unlist(unit_groups, use.names = FALSE)
  groups <- c(unit_groups, as.list(setdiff(units, grouped)))
  groups <- lapply(groups, function(g) g[g %in% units])
  groups <- groups[lengths(groups) > 0]
  units <- unlist(groups, use.names = FALSE)

  table <- invoice_table(payments, dates, units)
  table$date <- format(table$date)
  names(table)[names(table) == "keycards"] <- "Keycards"
  names(table)[names(table) == "keycard_units"] <- "Keycard drops"
  names(table)[names(table) == "date"] <- "Date"

  wb <- openxlsx::createWorkbook()
  openxlsx::addWorksheet(wb, sheet)
  openxlsx::writeData(wb, sheet, table)
  n <- nrow(table)
  last_row <- n + 1
  total_row <- n + 3
  all_cols <- seq_len(ncol(table))

  openxlsx::addStyle(wb, sheet, openxlsx::createStyle(fontName = "Arial"),
                     rows = seq_len(last_row), cols = all_cols, gridExpand = TRUE)
  openxlsx::addStyle(wb, sheet, openxlsx::createStyle(
    fontName = "Arial", fgFill = "#FFFF00", textDecoration = "bold",
    halign = "center", valign = "center"
  ), rows = 1, cols = all_cols, gridExpand = TRUE)

  # Totals row: one merged, summed cell per unit group, then key cards.
  openxlsx::writeData(wb, sheet, "Total", startRow = total_row, startCol = 1)
  col <- 2
  for (g in groups) {
    cols <- col:(col + length(g) - 1)
    if (length(cols) > 1) {
      openxlsx::mergeCells(wb, sheet, cols = cols, rows = total_row)
    }
    openxlsx::writeFormula(wb, sheet, sprintf(
      "SUM(%s2:%s%d)", openxlsx::int2col(min(cols)), openxlsx::int2col(max(cols)), last_row
    ), startCol = min(cols), startRow = total_row)
    col <- col + length(g)
  }
  openxlsx::writeFormula(wb, sheet, sprintf(
    "SUM(%s2:%s%d)", openxlsx::int2col(col), openxlsx::int2col(col), last_row
  ), startCol = col, startRow = total_row)
  openxlsx::addStyle(wb, sheet, openxlsx::createStyle(
    fontName = "Arial", fontColour = "#FF0000", fontSize = 14, halign = "center",
    valign = "center", border = "TopBottomLeftRight", borderColour = "black"
  ), rows = total_row, cols = seq_len(col), gridExpand = TRUE)

  openxlsx::setColWidths(wb, sheet, cols = 1, widths = 12)
  openxlsx::setColWidths(wb, sheet, cols = ncol(table), widths = 30)
  openxlsx::saveWorkbook(wb, path, overwrite = TRUE)
  invisible(path)
}

# Looks up the fee for each date (and unit) from a number or a data frame of
# fees with `from`, `fee`, and optionally `unit` columns.
fee_for <- function(fee, dates, units, arg) {
  if (is.numeric(fee) && length(fee) == 1) {
    return(rep(fee, length(dates)))
  }
  if (!is.data.frame(fee) || !all(c("from", "fee") %in% names(fee))) {
    cli::cli_abort(
      "{.arg {arg}} must be a number or a data frame with columns {.field from} and {.field fee}.",
      call = rlang::caller_env()
    )
  }
  fee$from <- as.Date(fee$from)
  if (!"unit" %in% names(fee)) fee$unit <- NA_character_
  vapply(seq_along(dates), function(i) {
    applies <- fee$from <= dates[i] & (is.na(fee$unit) | fee$unit %in% units[i])
    if (!any(applies)) {
      return(0)
    }
    candidates <- fee[applies, , drop = FALSE]
    # A unit-specific fee beats a general one; then the latest start date wins.
    candidates <- candidates[order(!is.na(candidates$unit), candidates$from, decreasing = TRUE), ]
    candidates$fee[1]
  }, numeric(1))
}

check_payments <- function(payments, call = rlang::caller_env()) {
  missing <- setdiff(c("date", "unit", "type", "amount"), names(payments))
  if (!is.data.frame(payments) || length(missing) > 0) {
    cli::cli_abort(
      "{.arg payments} must be a data frame from {.fn payment_schedule}.",
      call = call
    )
  }
}
