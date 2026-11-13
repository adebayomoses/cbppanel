## Submission

This is a new submission.

## R CMD check results

0 errors | 0 warnings | 1 note

* This is a new submission.

## Notes for CRAN

* All functions that download data are wrapped in `@examplesIf interactive()`
  because the downloads are large (the imputed panel is about 340 MB) and
  need internet access. Examples that run offline (`cbp_industries()`,
  `cbp_sources()`, `cbp_states()`, `cbp_cache_dir()`) are not wrapped.
* Tests do not use the internet: downloads are replaced with small fixtures
  through `testthat::local_mocked_bindings()`.
* Cached files are written only to `tools::R_user_dir("cbppanel", "cache")`
  or to a directory the user sets with `options(cbppanel.cache_dir = )`;
  tests use a temporary directory.

## Test environments

* Local Windows 10, R 4.5.1
