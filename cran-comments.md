## R CMD check results

0 errors | 0 warnings | 1 note

* This is a new release (`New submission`).

Checked with:
- `_R_CHECK_FORCE_SUGGESTS_=false _R_CHECK_LIMIT_CORES_=true _R_CHECK_CRAN_INCOMING_REMOTE_=true R CMD check --as-cran` (including full PDF reference manual build via `pdflatex`, 5 executable vignettes, and `pandoc`-checked `README.md` and `NEWS.md`)
- `urlchecker::url_check()` (0 URL issues across 13 URLs)
- `spelling::spell_check_package()` (0 misspellings)
- `testthat::test_local()` (658 passing expectations, 0 failures, 0 warnings, 0 skips; 93.66% line coverage via `covr::package_coverage()`)

## Test environments

- local macOS (aarch64-apple-darwin23), R 4.6.1
- GitHub Actions 5-platform matrix (`windows-latest` release, `macos-latest` release, `ubuntu-latest` devel/release/oldrel-1)

## Submission notes

- This is a new CRAN submission (`statci` 0.7.0).
- All examples, tests, and vignettes respect the 2-core CRAN limit
  (`_R_CHECK_LIMIT_CORES_=true`), operate completely offline, write temporary
  files only inside `tempdir()` with cleanup, guard all `Suggests` packages
  via `requireNamespace(..., quietly = TRUE)`, preserve `.Random.seed` via
  `withr`, and preserve graphics `par()` state via `on.exit()`.
- Formal DOI references are included in `DESCRIPTION` for exact binomial
  intervals (Clopper and Pearson, 1934) and Simulation-Based Calibration
  (Talts et al., 2018).
