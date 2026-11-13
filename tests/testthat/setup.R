# Keep the cache out of the user's directory during tests
withr::local_options(
  cbppanel.cache_dir = file.path(tempdir(), "cbppanel-test-cache"),
  .local_envir = teardown_env()
)
