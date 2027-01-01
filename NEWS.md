# Rbnb (development version)

* New `fetch_airbnb_emails()` downloads Airbnb emails from Gmail, with an
  optional JSON cache so later runs only download new emails.
  `read_email_json()` reads that cache, including `emails_from_api.json` files
  written by the earlier staycasa scripts.
* New `rbnb_auth()` authorises with Google using either a refresh token from
  environment variables (for GitHub Actions) or browser sign-in.
  `rbnb_has_auth()`, `rbnb_deauth()`, and `rbnb_scopes()` help manage it.
* Initial package scaffolding: tooling, CI workflows, and contributing guidelines.
