# Rbnb (development version)

* New `drive_upload()` uploads a file to a Google Drive folder, replacing a
  file of the same name and optionally converting it to a Google Doc or Sheet.
* New `gmail_send()` sends an email, with optional attachments, from the
  authorised Gmail account.
* New `line_push()` sends a LINE message through a Messaging API channel,
  splitting long text into several messages instead of cutting it off.
* New `payment_schedule()` lists what to pay cleaners: one cleaning per
  checkout and one key card drop-off per arriving guest, with fees that can
  change over time or differ per unit. `invoice_table()` lays the payments out
  per day and unit, and `write_invoice_xlsx()` saves a formatted Excel invoice
  whose totals row follows your `unit_groups`.
* New `cleaning_schedule()` builds a day-by-day table of checkouts (with
  whether to clean immediately), check-ins, and key card drop-offs;
  `format_schedule()` and `write_schedule()` turn it into the text schedule
  sent to cleaners. `keycard_drops()` decides when each arriving guest's card
  is dropped off, and `month_dates()` and `next_n_days()` pick date ranges.
* New `same_day_checkins()` and `format_same_day_message()` find and announce
  last-minute bookings arriving the day they were made.
* New `find_overlaps()` finds bookings that overlap in the same unit, and
  `cleaning_schedule()` warns about them. `build_reservations()` gains
  `booked_at` and `unresolved_change`, which flags accepted changes the emails
  don't describe (typically ones the host proposed).
* New `build_reservations()` turns Airbnb emails into one row per reservation,
  combining confirmations, arrival reminders, cancellations, and accepted
  changes (including changes to the number of guests only). Accepted changes
  are linked to their reservation through the Airbnb message thread.
* New `classify_airbnb_emails()` labels each Airbnb email by type, and
  `parse_confirmations()`, `parse_reminders()`, `parse_cancellations()`,
  `parse_change_requests()`, and `parse_confirmed_changes()` extract the
  details of each type.
* `build_reservations()` includes payment details from each booking's host
  payout section: `currency`, `guest_paid`, `accommodation`, `cleaning_fee`,
  `host_fee`, `adjustments`, and `payout`. New `summarise_payouts()` totals
  them per unit and month (or year), to track what each property earns.
* New `airbnb_listings()` lists the listings (room IDs and titles) found in
  your emails, to help map them to your own unit names.
* New `airbnb_locale()` and `airbnb_locales()`: email parsing rules are stored
  per language in `inst/locales/`. Traditional Chinese (`"zh-TW"`) is
  supported.
* New `fetch_airbnb_emails()` downloads Airbnb emails from Gmail, with an
  optional JSON cache so later runs only download new emails.
  `read_email_json()` reads that cache, including `emails_from_api.json` files
  written by the earlier staycasa scripts.
* New `rbnb_auth()` authorises with Google using either a refresh token from
  environment variables (for GitHub Actions) or browser sign-in.
  `rbnb_has_auth()`, `rbnb_deauth()`, and `rbnb_scopes()` help manage it.
* Initial package scaffolding: tooling, CI workflows, and contributing guidelines.
