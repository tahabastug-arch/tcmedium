## Test environments

* local macOS (aarch64-apple-darwin20), R 4.3.3 (`R CMD check --no-manual --as-cran`; local environment has no `pdflatex`)
* [Phase 4 placeholder: Win-Builder (R-release, R-devel) and R-hub cross-platform check results to be added prior to CRAN upload]

## R CMD check results

Local `R CMD check --no-manual --as-cran` results:
0 errors | 0 warnings | 2 notes

* `checking CRAN incoming feasibility ... NOTE`:
  * This is a new release (`New submission`).
  * `URL` / `BugReports` (`https://github.com/tahabastug-arch/tcmedium` and
    `/issues`) returned HTTP 404 locally because the public GitHub repository
    will be created in Phase 4 prior to CRAN submission (expected to clear once
    published).
* `checking for future file timestamps ... NOTE`:
  * `unable to verify current time` in the local macOS environment.
* Note on domain terms and proper nouns in `DESCRIPTION` and documentation:
  `Murashige`, `Skoog`, `Gamborg`, `Kuniyuki`, `Niedz`, `Evens` (primary
  authors of classical tissue culture media and ion-confounding methods),
  `chelate`, `mOsm` (milliosmoles), and `'lpSolve'` (CRAN package name).

## Downstream dependencies

There are currently no downstream dependencies for this package.
