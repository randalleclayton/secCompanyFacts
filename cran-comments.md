## Test environments

* local macOS, current R release
* win-builder (Windows Server 2022), R-devel

## R CMD check results

0 errors, 0 warnings, 1 note: this is a new submission.

## Notes for the reviewer

* "CIK" in DESCRIPTION is spelled correctly: it is the SEC's Central Index Key.
* Examples and vignette code download data from the US Securities and Exchange Commission (SEC).
  The SEC requires a contact address from everyone who downloads, given in the environment variable
  SEC_USER_AGENT, so the examples run only in an interactive session where it is set.
  The tests don't use the network.
* www.sec.gov answers some automated link checks with HTTP 403. The addresses work in a browser.
* Files are saved in `tools::R_user_dir("secCompanyFacts", "cache")`, or a folder the user
  chooses. `secClearCache()` deletes them.
* The code, tests and documentation were written mostly by Claude, Anthropic's AI model, under the
  maintainer's direction. The README says so too. The maintainer is responsible for the package.
