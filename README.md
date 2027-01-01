
<!-- README.md is generated from README.Rmd. Please edit that file -->

# Rbnb

<!-- badges: start -->

[![R-CMD-check](https://github.com/Russell-Shean/Rbnb/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/Russell-Shean/Rbnb/actions/workflows/R-CMD-check.yaml)
[![Codecov test
coverage](https://codecov.io/gh/Russell-Shean/Rbnb/graph/badge.svg)](https://app.codecov.io/gh/Russell-Shean/Rbnb)
<!-- badges: end -->

Airbnb doesn’t offer hosts an API, but it emails you about every
booking. Rbnb reads those emails from Gmail and turns them into a table
of reservations, then helps you run the day-to-day work of hosting:

- **Reservations:** one row per booking with dates, times, guests, and
  payouts, kept up to date with reminders, cancellations, and accepted
  changes.
- **Payouts:** what each property earns, per month or year.
- **Cleaning:** daily cleaning schedules and key card drop-offs for your
  team.
- **Cleaner invoices:** payment schedules and formatted Excel invoices.
- **Sharing:** upload to Google Drive, send Gmail, or message a LINE
  group.

> **Status:** early development. The API may change until version 1.0.0.
> Emails are currently read in Traditional Chinese (`"zh-TW"`); see
> `airbnb_locale()` to add other languages.

## Installation

You can install the development version of Rbnb from
[GitHub](https://github.com/Russell-Shean/Rbnb) with:

``` r
# install.packages("pak")
pak::pak("Russell-Shean/Rbnb")
```

## Example

After a one-time Google setup (see `vignette("Rbnb")`):

``` r
library(Rbnb)

emails <- fetch_airbnb_emails(cache = "data/airbnb_emails.json")
reservations <- build_reservations(emails, tz = "Asia/Taipei")

# What each unit earned per month
summarise_payouts(reservations)

# A cleaning schedule for the next 20 days, sent to the team on LINE
schedule <- cleaning_schedule(reservations, next_n_days(20))
line_push("C0123456789abcdef", format_schedule(schedule))
```

To run this every day without you, see `vignette("automation")`.

## Privacy

Downloaded emails and reservations contain your guests’ personal
details. Keep the cache file and anything derived from it out of public
repositories.

## Contributing

Contributions are welcome. Please read the [contributing
guidelines](.github/CONTRIBUTING.md) for the branching model, versioning
policy, and pull request process.

## Code of Conduct

Please note that the Rbnb project is released with a [Contributor Code
of
Conduct](https://contributor-covenant.org/version/2/1/CODE_OF_CONDUCT.html).
By contributing to this project, you agree to abide by its terms.
