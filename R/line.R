line_push_api <- "https://api.line.me/v2/bot/message/push"
line_max_chars <- 5000
line_max_messages <- 5

#' Send a LINE message
#'
#' Pushes a text message to a LINE user or group through a LINE Messaging API
#' channel (a LINE Official Account bot). Long text is split into several
#' messages at line breaks instead of being cut off.
#'
#' To set up a channel, see the [LINE Messaging API
#' documentation](https://developers.line.biz/en/docs/messaging-api/getting-started/).
#' Keep the channel access token out of your code: store it in the
#' `LINE_CHANNEL_ACCESS_TOKEN` environment variable (for example in
#' `.Renviron`, or as a GitHub Actions secret).
#'
#' @param to The user, group, or room ID to send to. Group IDs start with
#'   `"C"`, user IDs with `"U"`.
#' @param text The message text. `NULL` or `""` sends nothing, so you can pass
#'   the result of [format_same_day_message()] directly.
#' @param token The channel access token.
#' @returns The number of messages sent, invisibly.
#' @export
#' @examples
#' \dontrun{
#' schedule <- format_schedule(cleaning_schedule(reservations, next_n_days(20)))
#' line_push("C0123456789abcdef", paste(schedule, collapse = "\n"))
#' }
line_push <- function(to, text, token = Sys.getenv("LINE_CHANNEL_ACCESS_TOKEN")) {
  if (is.null(text) || !any(nzchar(text))) {
    return(invisible(0L))
  }
  if (!nzchar(token)) {
    cli::cli_abort(c(
      "A LINE channel access token is required.",
      "i" = "Set {.envvar LINE_CHANNEL_ACCESS_TOKEN} or pass {.arg token}."
    ))
  }
  chunks <- split_text(paste(text, collapse = "\n"), line_max_chars)
  batches <- split(chunks, ceiling(seq_along(chunks) / line_max_messages))
  for (batch in batches) {
    httr2::request(line_push_api) |>
      httr2::req_auth_bearer_token(token) |>
      httr2::req_body_json(list(
        to = to,
        messages = lapply(unname(batch), function(x) list(type = "text", text = x))
      )) |>
      httr2::req_retry(max_tries = 3) |>
      httr2::req_error(body = function(resp) {
        tryCatch(httr2::resp_body_json(resp)$message, error = function(e) NULL)
      }) |>
      httr2::req_perform()
  }
  invisible(length(chunks))
}

# Splits text into pieces of at most `max` characters, breaking at line breaks
# where possible.
split_text <- function(text, max) {
  lines <- strsplit(text, "\n", fixed = TRUE)[[1]]
  # Break any single line that is itself too long.
  lines <- unlist(lapply(lines, function(l) {
    if (nchar(l) <= max) return(l)
    starts <- seq(1, nchar(l), by = max)
    substring(l, starts, pmin(starts + max - 1, nchar(l)))
  }))
  chunks <- character()
  current <- NULL
  for (l in lines) {
    candidate <- if (is.null(current)) l else paste0(current, "\n", l)
    if (nchar(candidate) > max) {
      chunks <- c(chunks, current)
      current <- l
    } else {
      current <- candidate
    }
  }
  c(chunks, current)
}
