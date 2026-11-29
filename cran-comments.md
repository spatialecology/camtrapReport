# camtrapReport 1.0.73: response to CRAN review

Thank you for reviewing the submission. The changes and retained behavior are
summarized below. We request clarification on the dedicated installer and
explicit RNG replay cases rather than claiming those policy concerns are resolved.

## Responses to the four comments

1. **Software, package and API names.** DESCRIPTION now quotes
   'Global Biodiversity Information Facility Species' before API. Other
   software/package names in Description were already quoted, and their
   capitalization is preserved. Title contains no software or package name.

2. **Suppressible console output.** Installer status output now uses `message()`
   and can be suppressed with `suppressMessages()`. Existing display methods
   and calls writing report files retain their intended output. The installer's
   behavior and invisible NULL return value are preserved.

3. **Global-environment modifications.** The ordinary seeded-calculation helper
   now uses `withr::with_seed()`. Regression tests verify preservation of caller
   RNG state after success and errors, including an initially absent seed.
   The explicit GUI reproducibility workflow remains unchanged: capture can
   initialize a missing RNG state, and the user-run replay script assigns the
   saved complete `.Random.seed` vector and registers restoration of the prior
   RNG kind/state with `on.exit()`. These operations preserve stochastic replay;
   they are not invoked by package loading or package examples. We disclose
   these remaining `.GlobalEnv` assignments and request CRAN's assessment of
   this explicit replay use. We do not claim all global-state access is removed
   or that the fresh-process replay test ran in this validation environment.

4. **Package installation.** `install_all()` is retained as a dedicated,
   explicitly invoked installer, as contemplated by the
   [CRAN Cookbook](https://contributor.r-project.org/cran-cookbook/code_issues.html#installing-software).
   Actual installation through 'pak', updates, defaults, custom module discovery
   through `dir`, remote dependencies, argument forwarding and the compatibility
   alias are preserved. No mandatory argument or confirmation step was added.
   Executable installation examples were removed; installer tests mock the
   backend and do not install dependencies. We request clarification of the
   reviewer's installation restriction and the Cookbook's home-filespace
   guidance for this dedicated installer, since a normal R library can reside
   in the user's home directory. We have not restricted that behavior or
   represented this concern as resolved.

## Verified validation

Windows 11 x64, R 4.5.3; `R CMD check --as-cran --run-donttest`:
**0 errors, 0 warnings, 2 NOTEs**. Vignette rebuilding and PDF/HTML manuals passed.
The full test suite recorded **2,647 passing assertions**, no failures or
warnings, and two skips:

- The fresh-process GUI replay test requires unavailable 'gt'.
- The symbolic-link overwrite test is explicitly skipped on Windows.

Overall test-based package R-code coverage from 'covr' 3.6.5 is **85.17%**
(11,606 of 13,627 lines). The saved coverage object was independently verified.
An optional per-file summary command failed after the valid coverage results
had been saved; this did not invalidate the measurement. No new coverage
exclusions or reduced test filter were used.

No check stage was disabled. `NOT_CRAN=true` enabled normally CRAN-skipped tests;
`_R_CHECK_FORCE_SUGGESTS_=true` and remote incoming checks were enabled. These are
local Windows results, not new Linux/macOS or R-devel results.

## Explanation of the two NOTEs

1. **Incoming feasibility.** The check identifies a new submission and lists
   optional 'camtrapDensity' outside mainstream repositories. Its repository
   is declared in Additional_repositories, and availability was reported as
   `yes`. The package page
   <https://camera-traps.r-universe.dev/camtrapReport> returned HTTP 403.
   Follow-up requests also received a Cloudflare challenge response
   (`Cf-Mitigated: challenge`). This demonstrates blocked automated access from
   the validation environment, not that the page is missing. The URL was
   retained; the URL-check finding remains unresolved.

2. **Example timings.** Both flagged examples completed successfully:

   | Example | User CPU (s) | System CPU (s) | Elapsed (s) |
   | --- | ---: | ---: | ---: |
   | report | 4.52 | 0.47 | 7.76 |
   | camData | 3.30 | 0.56 | 5.45 |

   The examples already use the small bundled dataset; the report example
   renders only the introduction. No examples were disabled to hide these
   timings, and analytical functionality was not changed solely to meet the
   five-second threshold. The timing NOTE remains for CRAN's consideration.

Installed size was reported as **INFO**, not a third NOTE: 13.0 MB, including
7.0 MB in `external` and 4.5 MB in `R`.

The dedicated installer, explicit RNG replay, automated URL access and example
timings are disclosed for review; CRAN acceptance is not presumed. Complete
local evidence is retained in `cran-readiness/final-approved-20261129/`.
