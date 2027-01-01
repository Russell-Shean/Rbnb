test_that("rbnb_scopes builds the requested scope list", {
  expect_length(rbnb_scopes(), 3)
  expect_equal(
    rbnb_scopes(gmail_send = FALSE, drive = FALSE),
    "https://www.googleapis.com/auth/gmail.readonly"
  )
})

test_that("rbnb_auth requires a client ID and secret", {
  expect_error(rbnb_auth(client_id = "", client_secret = ""), "client ID and secret")
})

test_that("rbnb_auth errors without a refresh token when not interactive", {
  rlang::local_interactive(FALSE)
  expect_error(
    rbnb_auth(client_id = "id", client_secret = "secret", refresh_token = ""),
    "non-interactive"
  )
})

test_that("rbnb_auth uses a refresh token and stores the access token", {
  withr::defer(rbnb_deauth())
  httr2::local_mocked_responses(function(req) {
    expect_match(req$url, "oauth2.googleapis.com/token")
    json_response(list(access_token = "abc", expires_in = 3600, token_type = "Bearer"))
  })

  rbnb_deauth()
  expect_false(rbnb_has_auth())
  rbnb_auth(client_id = "id", client_secret = "secret", refresh_token = "r")
  expect_true(rbnb_has_auth())
  expect_equal(Rbnb:::google_access_token(), "abc")

  rbnb_deauth()
  expect_false(rbnb_has_auth())
})

test_that("google_access_token refreshes an expired token", {
  withr::defer(rbnb_deauth())
  n <- 0
  httr2::local_mocked_responses(function(req) {
    n <<- n + 1
    json_response(list(access_token = paste0("tok", n), expires_in = 3600, token_type = "Bearer"))
  })
  rbnb_auth(client_id = "id", client_secret = "secret", refresh_token = "r")
  auth_env <- Rbnb:::.rbnb_auth
  auth_env$token$expires_at <- unclass(Sys.time()) - 10
  expect_equal(Rbnb:::google_access_token(), "tok2")
})
