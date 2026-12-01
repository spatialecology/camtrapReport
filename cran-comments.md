# camtrapReport 1.0.73 – CRAN resubmission

Thank you for reviewing our submission. We have addressed the four reviewer comments as follows.

## Responses to reviewer comments

### 1. Software, package and API names

The DESCRIPTION title and description have been reviewed to ensure that software, package and API names are appropriately enclosed in single quotation marks, respecting case sensitivity.

### 2. Suppressible console output

Informational console output has been revised to use `message()` or other appropriate suppressible mechanisms. Legitimate display methods, interactive output and report-generation content have been retained.

### 3. Global environment and RNG management

Seeded REM calculations now use `withr::with_seed()` to preserve the caller's RNG state, including when errors occur.

Users can explicitly disable package-imposed seeding using `seed = "none"`, including through the `rem_seed` and `eow_rem_seed` report settings. In this mode, calculations use the ordinary R RNG stream without imposing a fixed seed. The existing meaning of `seed = NULL` has been retained for backward compatibility. Seeded and unseeded cache entries are separated.

Exported reproducibility workflows now run in a separate R process, including when initiated through `source()`. Recorded RNG states are restored within that process without modifying the caller's workspace or RNG state.

The interactive Shiny application retains RNG state capture for workflow reproducibility, initialising the state only when absent. This operation is specific to the interactive GUI.

Targeted regression tests verify caller-state preservation, explicit seeding opt-out, cache separation, replay isolation and numerical equivalence for the numeric seeds examined.

### 4. Package installation

Regular package functions do not automatically install dependencies. Missing-dependency messages direct users to manual installation or the dedicated installer.

The `install_all()` function is retained exclusively for explicit, user-initiated dependency installation, consistent with the dedicated-function guidance in the [CRAN Cookbook](https://contributor.r-project.org/cran-cookbook/code_issues.html#installing-software). It supports dependency discovery for both built-in and user-defined modules.

Examples, tests and vignettes do not perform actual package installation. Installer tests use mocked installation backends.

## Test environments

- Local Windows 11 x64, R 4.5.3
- Win-builder R-release, R 4.6.2 (2026-10-29)
- Win-builder R-devel (2026-11-17, r90926)

## R CMD check results

| Environment | Errors | Warnings | NOTEs |
|---|---:|---:|---:|
| Local Windows (`--as-cran`) | 0 | 0 | 2 |
| Win-builder R-release | 0 | 0 | 1 |
| Win-builder R-devel | 0 | 0 | 1 |

Package installation, examples, tests, documentation, vignette rebuilding and PDF/HTML manual checks passed in all three environments.

An additional targeted regression suite recorded 226 passing expectations across 27 tests, with no failures or skips.

## Explanation of NOTEs

The incoming feasibility NOTE on both Win-builder platforms concerns the new submission and the optional package 'camtrapDensity', which is not currently available from mainstream repositories. Its repository is declared in `Additional_repositories`, and its availability there was confirmed by the incoming feasibility checks.

Although 'camtrapDensity' was unavailable during the Win-builder checks, both checks completed successfully.

The local check additionally reported an HTTP 403 response for the R-universe package URL and an inability to verify the current time. Neither issue was reported by Win-builder.

## Additional information

The package has successfully completed independent rOpenSci software peer review:

https://github.com/ropensci/software-review/issues/799

The package is available through the rOpenSci package repository:

https://packages.ropensci.org/camtrapReport