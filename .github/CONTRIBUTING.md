# Contributing to Rbnb

Thanks for helping improve Rbnb. This guide covers how we work: reporting
issues, setting up a development environment, the branching model, versioning,
coding standards, and how changes get reviewed and released.

By taking part in this project you agree to follow our
[Code of Conduct](../CODE_OF_CONDUCT.md).

## Contents

- [Reporting bugs and requesting features](#reporting-bugs-and-requesting-features)
- [Development setup](#development-setup)
- [Branching model](#branching-model)
- [Commit messages](#commit-messages)
- [Semantic versioning](#semantic-versioning)
- [Coding standards](#coding-standards)
- [Documentation](#documentation)
- [Testing](#testing)
- [Pull requests](#pull-requests)
- [Continuous integration](#continuous-integration)
- [Release process](#release-process)
- [Hotfixes](#hotfixes)

## Reporting bugs and requesting features

- Search [existing issues](https://github.com/Russell-Shean/Rbnb/issues) first.
- Use the issue templates. For bugs, include a **minimal reproducible example**
  made with [reprex](https://reprex.tidyverse.org/) (`reprex::reprex()`) and the
  output of `sessionInfo()`.
- For anything larger than a small fix, open an issue to discuss the change
  before writing code. It saves everyone time if the approach is agreed first.

## Development setup

1. Fork the repository (external contributors) or clone it directly
   (maintainers), then check out `develop`:

   ```sh
   git clone https://github.com/Russell-Shean/Rbnb.git
   cd Rbnb
   git checkout develop
   ```

2. Install the development tooling and the package's dependencies:

   ```r
   install.packages(c("devtools", "usethis", "roxygen2", "testthat",
                      "lintr", "styler", "covr", "pkgdown", "rmarkdown"))
   devtools::install_dev_deps()
   ```

3. Confirm everything works before you change anything:

   ```r
   devtools::check()
   ```

Opening `Rbnb.Rproj` in RStudio (or Positron) sets the working directory and
enables the package build tools.

## Branching model

We use a lightweight Git Flow with two long-lived branches:

| Branch      | Purpose                                                                 | Version format  |
|-------------|-------------------------------------------------------------------------|-----------------|
| `main`      | Released code only. Every commit on `main` is a tagged release.        | `X.Y.Z`         |
| `develop`   | Integration branch. The next release is assembled here.                | `X.Y.Z.9000`    |

Short-lived branches are created from, and merged back into, these:

| Prefix       | Branch from | Merge into           | Use for                                        |
|--------------|-------------|----------------------|------------------------------------------------|
| `feature/`   | `develop`   | `develop`            | New functionality (`feature/listing-scraper`) |
| `fix/`       | `develop`   | `develop`            | Non-urgent bug fixes (`fix/123-na-prices`)     |
| `docs/`      | `develop`   | `develop`            | Documentation-only changes                     |
| `chore/`     | `develop`   | `develop`            | Tooling, CI, refactoring, dependencies         |
| `release/`   | `develop`   | `main`, then `develop` | Preparing a release (`release/0.2.0`)        |
| `hotfix/`    | `main`      | `main`, then `develop` | Urgent fixes to a release (`hotfix/0.2.1`)   |

Rules:

- **Never commit directly to `main` or `develop`.** All changes arrive by pull
  request.
- Only `release/*` and `hotfix/*` branches may be merged into `main`; CI
  enforces this.
- Keep branches focused and short-lived. Rebase on (or merge in) the latest
  `develop` before asking for review if your branch has fallen behind.
- Include the issue number in the branch name when there is one
  (`fix/123-na-prices`).
- Delete the branch after it is merged.

Recommended branch protection (set in GitHub under *Settings → Branches*) for
both `main` and `develop`: require a pull request, at least one approving
review, passing status checks (R-CMD-check, lint, test-coverage,
version-check), and up-to-date branches before merging.

## Commit messages

We follow [Conventional Commits](https://www.conventionalcommits.org/):

```
<type>(<optional scope>): <short summary in the imperative mood>

<optional body: what changed and why>

<optional footer: "Closes #123", "BREAKING CHANGE: ...">
```

Common types: `feat`, `fix`, `docs`, `test`, `refactor`, `perf`, `style`,
`chore`, `ci`, `build`.

Examples:

```
feat(listings): add get_listings() for city-level listing data
fix: return NA instead of erroring on missing prices (#42)
docs: add vignette on cleaning calendar data
```

The commit type maps to the version bump at release time: `fix` → patch,
`feat` → minor, and any commit with `BREAKING CHANGE:` (or `!` after the type,
e.g. `feat!:`) → major.

## Semantic versioning

Rbnb follows [Semantic Versioning 2.0.0](https://semver.org/) using the
[tidyverse R package convention](https://r-pkgs.org/lifecycle.html#sec-lifecycle-version-number)
for development versions.

Given a version `MAJOR.MINOR.PATCH`:

- **MAJOR**: incompatible (breaking) API changes, such as removing or renaming
  an exported function or argument, or changing a return type.
- **MINOR**: new, backward-compatible functionality.
- **PATCH**: backward-compatible bug fixes.

Development versions add a fourth component, `.9000`, to the last release:
after releasing `0.2.0`, `develop` moves to `0.2.0.9000`. The `.9000` signals
"unreleased code built on top of 0.2.0". It may be bumped to `.9001`, `.9002`,
... to flag significant changes during development.

While the package is below `1.0.0` the API is considered unstable and minor
releases may contain breaking changes; these must still be called out in
`NEWS.md`. Version `1.0.0` marks the first stable API.

Version numbers live only in `DESCRIPTION`. Change them with usethis rather
than by hand:

```r
usethis::use_version("patch")   # or "minor" / "major": sets a release version
usethis::use_dev_version()      # after a release: adds the .9000 suffix
```

Deprecations follow the [lifecycle](https://lifecycle.r-lib.org/) package's
approach: deprecate with a warning in one minor release before removing in a
later major (or, pre-1.0, minor) release.

### NEWS.md

Every user-facing change needs a bullet in `NEWS.md` under the
`# Rbnb (development version)` heading, added in the same pull request as the
change. Mention the issue or PR number and, for external contributors, credit
the author:

```markdown
# Rbnb (development version)

* `get_listings()` gains a `currency` argument (#51, @username).
* Fixed `clean_calendar()` dropping rows with missing prices (#42).
```

## Coding standards

- Follow the [tidyverse style guide](https://style.tidyverse.org/). Format
  code with `styler::style_pkg()` and check it with `lintr::lint_package()`
  (configured in `.lintr`; CI runs the linter on every pull request).
- Use `snake_case` for function and variable names.
- Call functions from other packages with `pkg::fun()`, and declare every
  dependency with `usethis::use_package("pkg")` so it is listed in
  `DESCRIPTION`. Do not use `library()` or `require()` inside package code.
- Prefer a small number of well-maintained dependencies; justify new ones in
  your pull request.
- Validate user input early and raise informative errors, preferably with
  `cli::cli_abort()`.
- Never commit secrets (API keys, tokens, `.Renviron`). Read credentials from
  environment variables.

## Documentation

- Document every exported function with [roxygen2](https://roxygen2.r-lib.org/)
  comments, including `@param`, `@returns`, `@export`, and a runnable
  `@examples` section.
- Run `devtools::document()` after changing roxygen comments and commit the
  regenerated `man/*.Rd` files and `NAMESPACE`. Never edit those files by hand.
- Edit `README.Rmd`, never `README.md`, then rebuild it with
  `devtools::build_readme()` and commit both. A pre-commit hook blocks commits
  where `README.Rmd` is newer than `README.md`.
- Longer guides belong in vignettes (`usethis::use_vignette("name")`).
- Check the website locally with `pkgdown::build_site()` when you change
  documentation structure or `_pkgdown.yml`.

## Testing

- Tests use [testthat](https://testthat.r-lib.org/) (3rd edition) and live in
  `tests/testthat/`. Create a test file to match a source file with
  `usethis::use_test()`: `R/listings.R` pairs with
  `tests/testthat/test-listings.R`.
- New features need tests; bug fixes need a test that fails before the fix and
  passes after it.
- Tests must not depend on network access or external services unless skipped
  with `testthat::skip_on_cran()` / `skip_if_offline()`. Prefer small fixture
  data or mocking (`testthat::local_mocked_bindings()`).
- **Never commit real emails or anything derived from them.** Airbnb emails
  contain guests' names, contact details, and booking codes. Build test data
  with the synthetic email helpers in `tests/testthat/helper-airbnb-emails.R`,
  using made-up names, confirmation codes (`HMTEST0001`), room IDs, and
  listing titles. Check real-data behaviour locally, outside the repository.
- Email parsing rules live in `inst/locales/<code>.json`. To support a new
  email language, add a file there with the same fields as `zh-TW.json`,
  plus synthetic test emails in that language.
- Run the suite with `devtools::test()` and check coverage with
  `covr::report()`. Aim to keep coverage from falling with each pull request.

## Pull requests

1. Create your branch from `develop` using the naming rules above.
2. Make your changes, with tests, documentation, and a `NEWS.md` entry.
3. Before pushing, run locally:

   ```r
   devtools::document()
   styler::style_pkg()
   lintr::lint_package()
   devtools::check()   # must finish with 0 errors, 0 warnings, 0 notes
   ```

   Until the first release, `R CMD check` reports one expected note,
   "No news entries found", because R does not parse the
   `(development version)` NEWS heading. It goes away once `NEWS.md` has a
   released version.

4. Open a pull request into `develop` (or `main` for release/hotfix branches)
   and fill in the template. Link the issue it resolves (`Closes #123`).
5. Keep the pull request focused on one change. Large changes are easier to
   review when split up.
6. At least one maintainer approval and passing CI are required to merge.
   Address review comments with new commits; don't force-push over history a
   reviewer has already seen.
7. Feature PRs into `develop` are **squash-merged**, using a Conventional Commit
   message as the squash title. Release and hotfix PRs into `main` use a
   **merge commit** so `main` and `develop` share history.

## Continuous integration

GitHub Actions workflows in `.github/workflows/`:

| Workflow              | Runs on                                   | What it does                                                      |
|-----------------------|-------------------------------------------|-------------------------------------------------------------------|
| `R-CMD-check.yaml`    | Pushes to `main`/`develop`, all PRs       | `R CMD check` on macOS, Windows, and Ubuntu (R devel, release, oldrel-1) |
| `test-coverage.yaml`  | Pushes to `main`/`develop`, all PRs       | Measures test coverage with covr and uploads it to Codecov       |
| `lint.yaml`           | Pushes to `main`/`develop`, all PRs       | Runs `lintr::lint_package()`                                      |
| `version-check.yaml`  | PRs into `main` and `develop`             | Enforces the version format, version increase, and NEWS heading  |
| `pkgdown.yaml`        | Pushes to `main`, releases, PRs           | Builds the pkgdown site; deploys to GitHub Pages from `main` only |
| `release.yaml`        | Pushes to `main`                          | Tags `vX.Y.Z` and publishes a GitHub release from `NEWS.md`      |

A pull request cannot be merged until the checks pass.

## Release process

Releases are cut by maintainers.

1. Create a release branch from an up-to-date `develop`:

   ```sh
   git checkout develop && git pull
   git checkout -b release/0.2.0
   ```

2. Set the release version (choose the bump from the changes since the last
   release; see [Semantic versioning](#semantic-versioning)):

   ```r
   usethis::use_version("minor")
   ```

   This updates `DESCRIPTION` and renames the `NEWS.md` heading to
   `# Rbnb 0.2.0`. Tidy the NEWS bullets into sections (for example
   *Breaking changes*, *New features*, *Bug fixes*) if there are many.

3. Run `devtools::check()` and, if preparing a CRAN submission,
   `devtools::check_win_devel()` and `urlchecker::url_check()`.

4. Open a PR from `release/0.2.0` into `main`. Only release fixes go on the
   release branch at this point, with no new features.

5. After it is merged with a merge commit, the `release` workflow tags `v0.2.0`
   and publishes a GitHub release with the NEWS section as release notes. The
   pkgdown site is redeployed.

6. Merge `main` back into `develop` and start the next development cycle:

   ```sh
   git checkout develop && git pull
   git merge --no-ff origin/main
   ```

   ```r
   usethis::use_dev_version()   # 0.2.0 -> 0.2.0.9000, adds a new NEWS heading
   ```

   Commit and open a PR into `develop` (`chore: begin 0.2.0.9000 development`).

7. If submitting to CRAN, run `devtools::submit_cran()` from the tagged release
   commit.

## Hotfixes

For an urgent bug in a released version:

1. Branch from `main`: `git checkout -b hotfix/0.2.1 origin/main`.
2. Fix the bug, add a test and a NEWS entry, then run
   `usethis::use_version("patch")`.
3. Open a PR into `main`. After merging, the release workflow tags `v0.2.1`.
4. Merge `main` back into `develop` so the fix is not lost, resolving the
   version conflict in favour of `develop`'s `.9000` version (bump it with
   `usethis::use_dev_version()` if `develop` is now behind the hotfix).

## Questions

Open a [discussion or issue](https://github.com/Russell-Shean/Rbnb/issues) if
anything here is unclear. Improvements to this guide are welcome too.
