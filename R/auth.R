# Package-level authentication state. Holds the OAuth client, the refresh
# token, and the most recent access token.
.rbnb_auth <- new.env(parent = emptyenv())

google_auth_url <- "https://accounts.google.com/o/oauth2/v2/auth"
google_token_url <- "https://oauth2.googleapis.com/token"

#' Google API scopes used by Rbnb
#'
#' The scopes requested when authorising interactively with [rbnb_auth()].
#' Reading email needs `gmail.readonly`; sending email needs `gmail.send`;
#' uploading files to Google Drive needs `drive`.
#'
#' @param gmail_read,gmail_send,drive Whether to include each scope.
#' @returns A character vector of scope URLs.
#' @export
#' @examples
#' rbnb_scopes()
#' rbnb_scopes(gmail_send = FALSE, drive = FALSE)
rbnb_scopes <- function(gmail_read = TRUE, gmail_send = TRUE, drive = TRUE) {
  c(
    if (gmail_read) "https://www.googleapis.com/auth/gmail.readonly",
    if (gmail_send) "https://www.googleapis.com/auth/gmail.send",
    if (drive) "https://www.googleapis.com/auth/drive"
  )
}

#' Authorise Rbnb to use your Google account
#'
#' Rbnb talks to Gmail and Google Drive with an OAuth client that you create in
#' your own Google Cloud project (see `vignette("Rbnb")`). There are two ways
#' to authorise:
#'
#' * **Refresh token (non-interactive, e.g. GitHub Actions).** Set the
#'   `GOOGLE_OAUTH_CLIENT_ID`, `GOOGLE_OAUTH_CLIENT_SECRET`, and
#'   `GOOGLE_OAUTH_REFRESH_TOKEN` environment variables, or pass them as
#'   arguments. No browser is needed.
#' * **Browser sign-in (interactive).** If no refresh token is available and the
#'   session is interactive, a browser window opens for you to sign in. The
#'   returned token includes a refresh token; save it (for example in
#'   `.Renviron`, never in Git) to skip the browser next time.
#'
#' You don't normally need to call this yourself: functions that talk to Google
#' call it automatically with the environment variables the first time they
#' need a token.
#'
#' @param client_id,client_secret The OAuth client ID and secret from your
#'   Google Cloud project.
#' @param refresh_token A Google OAuth refresh token. If empty, Rbnb falls back
#'   to browser sign-in.
#' @param scopes Scopes to request during browser sign-in. Ignored when using a
#'   refresh token, which keeps the scopes it was originally granted.
#' @returns The OAuth token, invisibly. During browser sign-in,
#'   `token$refresh_token` holds the refresh token to save.
#' @seealso [rbnb_has_auth()], [rbnb_deauth()], [rbnb_scopes()]
#' @export
#' @examples
#' \dontrun{
#' # Non-interactive, reading credentials from environment variables:
#' rbnb_auth()
#'
#' # Interactive, first time:
#' token <- rbnb_auth(refresh_token = "")
#' # Then add GOOGLE_OAUTH_REFRESH_TOKEN=<token$refresh_token> to .Renviron
#' }
rbnb_auth <- function(client_id = Sys.getenv("GOOGLE_OAUTH_CLIENT_ID"),
                      client_secret = Sys.getenv("GOOGLE_OAUTH_CLIENT_SECRET"),
                      refresh_token = Sys.getenv("GOOGLE_OAUTH_REFRESH_TOKEN"),
                      scopes = rbnb_scopes()) {
  if (!nzchar(client_id) || !nzchar(client_secret)) {
    cli::cli_abort(c(
      "A Google OAuth client ID and secret are required.",
      "i" = "Set {.envvar GOOGLE_OAUTH_CLIENT_ID} and
             {.envvar GOOGLE_OAUTH_CLIENT_SECRET}, or pass
             {.arg client_id} and {.arg client_secret}.",
      "i" = "See {.code vignette(\"Rbnb\")} for how to create them."
    ))
  }

  client <- httr2::oauth_client(
    id = client_id,
    secret = client_secret,
    token_url = google_token_url,
    name = "Rbnb"
  )

  if (nzchar(refresh_token)) {
    token <- httr2::oauth_flow_refresh(client, refresh_token = refresh_token)
  } else if (rlang::is_interactive()) {
    token <- httr2::oauth_flow_auth_code(
      client,
      auth_url = google_auth_url,
      scope = paste(scopes, collapse = " "),
      pkce = TRUE,
      # Ask Google for a refresh token, and for a new one even if this client
      # was authorised before.
      auth_params = list(access_type = "offline", prompt = "consent")
    )
    refresh_token <- token$refresh_token %||% ""
    if (nzchar(refresh_token)) {
      cli::cli_inform(c(
        "v" = "Signed in to Google.",
        "i" = "To skip the browser next time, save {.code token$refresh_token}
               from the returned value as {.envvar GOOGLE_OAUTH_REFRESH_TOKEN}
               in {.file .Renviron}. Never commit it to Git."
      ))
    }
  } else {
    cli::cli_abort(c(
      "No Google refresh token available in a non-interactive session.",
      "i" = "Set {.envvar GOOGLE_OAUTH_REFRESH_TOKEN}, or run
             {.fn rbnb_auth} interactively once to get one."
    ))
  }

  .rbnb_auth$client <- client
  .rbnb_auth$refresh_token <- refresh_token
  .rbnb_auth$token <- token
  invisible(token)
}

#' Check or clear Rbnb's Google authorisation
#'
#' `rbnb_has_auth()` reports whether Rbnb currently holds a Google token.
#' `rbnb_deauth()` forgets it, so the next Google call authorises again.
#'
#' @returns `rbnb_has_auth()` returns `TRUE` or `FALSE`. `rbnb_deauth()`
#'   returns `NULL`, invisibly.
#' @export
#' @examples
#' rbnb_has_auth()
rbnb_has_auth <- function() {
  !is.null(.rbnb_auth$token)
}

#' @rdname rbnb_has_auth
#' @export
rbnb_deauth <- function() {
  rm(list = ls(.rbnb_auth), envir = .rbnb_auth)
  invisible(NULL)
}

# Returns a valid access token string, authorising or refreshing as needed.
google_access_token <- function() {
  if (!rbnb_has_auth()) {
    rbnb_auth()
  }
  token <- .rbnb_auth$token
  expires_at <- token$expires_at %||% Inf
  if (expires_at < unclass(Sys.time()) + 60) {
    if (!nzchar(.rbnb_auth$refresh_token %||% "")) {
      cli::cli_abort(c(
        "The Google access token expired and there is no refresh token.",
        "i" = "Run {.fn rbnb_auth} again."
      ))
    }
    token <- httr2::oauth_flow_refresh(
      .rbnb_auth$client,
      refresh_token = .rbnb_auth$refresh_token
    )
    .rbnb_auth$token <- token
  }
  token$access_token
}
