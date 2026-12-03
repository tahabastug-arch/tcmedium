## Test environments

* local macOS arm64 (aarch64-apple-darwin20), R 4.3.3 (`R CMD check --no-manual --as-cran`; local environment has no `pdflatex`; 671 passing `testthat` assertions)
* win-builder Windows Server 2022 x64 (`R-release`, R 4.6.2 ucrt; 4 s install, 103 s check)
* win-builder Windows Server 2022 x64 (`R-devel`, R Under development 2026-11-17 r90926 ucrt; 4 s install, 107 s check)

## R CMD check results

* local macOS arm64 (R 4.3.3): 0 errors | 0 warnings | 2 notes
* win-builder R-release (R 4.6.2 ucrt): 0 errors | 0 warnings | 1 note
* win-builder R-devel (2026-11-17 r90926 ucrt): 0 errors | 0 warnings | 1 note

### Notes

* `checking CRAN incoming feasibility ... NOTE`:
  * This is a new release (`New submission`).
  * `Possibly misspelled words in DESCRIPTION`:
    * `DKW`: Driver and Kuniyuki Walnut (1984) standard woody-plant tissue culture medium.
    * `Murashige`, `Skoog`: authors of Murashige and Skoog (1962) basal medium.
    * `Niedz`: author of Niedz (2016) ion-space medium formulation method.
  * The transient `www.gnu.org` timeout reported for the GPL badge in `README.md` during win-builder checks was resolved by switching the license link to CRAN's canonical URL `https://www.r-project.org/Licenses/GPL-3` (verified HTTP 200).
* `checking for future file timestamps ... NOTE` (local macOS only):
  * `unable to verify current time` in the local macOS environment; cleared on both win-builder environments.

## Downstream dependencies

There are currently no downstream dependencies for this package.
