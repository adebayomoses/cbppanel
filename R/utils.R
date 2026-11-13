or_default <- function(x, y) if (is.null(x)) y else x

now_utc <- function() {
  format(Sys.time(), "%Y-%m-%d %H:%M:%S UTC", tz = "UTC")
}

as_years <- function(years, min_year = 1975L, max_year = 2100L,
                     arg = "years") {
  if (!is.numeric(years) || length(years) == 0 || anyNA(years) ||
      any(years != round(years))) {
    cli::cli_abort("{.arg {arg}} must be a vector of whole years.")
  }
  years <- sort(unique(as.integer(years)))
  if (any(years < min_year | years > max_year)) {
    cli::cli_abort(
      "{.arg {arg}} must lie between {min_year} and {max_year}."
    )
  }
  years
}

# Two-digit year used in Census file names (1998 -> "98", 2022 -> "22").
yy <- function(year) sprintf("%02d", as.integer(year) %% 100L)

# Five-character county GEOID from state and county FIPS codes.
make_geoid <- function(state_fips, county_fips) {
  sprintf("%02d%03d", as.integer(state_fips), as.integer(county_fips))
}

empty_df <- function(...) {
  cols <- list(...)
  as.data.frame(cols, stringsAsFactors = FALSE)
}
