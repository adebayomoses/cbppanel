test_that("efsy_aggregate keeps manufacturing and sums to three digits", {
  con <- textConnection(efsy_lines)
  on.exit(close(con))
  out <- efsy_aggregate(con, chunk_size = 3)
  expect_named(out, c("geoid", "year", "naics3", "emp", "source"))
  expect_false(any(out$year > 2016))
  expect_false(any(out$naics3 == "221"))
  food <- out[out$geoid == "01001" & out$naics3 == "311", ]
  expect_identical(food$emp, 12.5)
  expect_true("unassigned" %in% out$naics3)
  expect_setequal(unique(out$geoid), c("01001", "42001", "36005"))
})

test_that("cbp_parse handles suppression before 2017", {
  con <- textConnection(cbp_2010_lines)
  on.exit(close(con))
  out <- cbp_parse(con, 2010)
  expect_setequal(out$naics3, c("31-33", "311", "322"))
  expect_true(is.na(out$emp[out$naics3 == "311"]))
  expect_identical(out$emp_flag[out$naics3 == "311"], "F")
  expect_identical(out$est[out$naics3 == "311"], 27L)
  expect_identical(out$emp[out$naics3 == "31-33"], 3621)
  expect_false(any(out$geoid == "01999"))
})

test_that("cbp_parse reads noise flags from 2017 onward", {
  con <- textConnection(cbp_2021_lines)
  on.exit(close(con))
  out <- cbp_parse(con, 2021)
  expect_identical(out$emp_flag[out$naics3 == "325"], "J")
  expect_false(anyNA(out$emp))
  expect_identical(unique(out$year), 2021L)
})

test_that("fetch_cbp uses the cache and skips failed years", {
  calls <- 0
  local_mocked_bindings(cbp_download = function(year) {
    calls <<- calls + 1
    if (year == 2020) {
      cli::cli_abort("down", class = "cbppanel_http_error")
    }
    con <- textConnection(cbp_2021_lines)
    on.exit(close(con))
    cbp_parse(con, year)
  })
  cbp_cache_clear()
  expect_warning(out <- fetch_cbp(2020:2021), "Skipping CBP 2020")
  expect_identical(unique(out$year), 2021L)
  fetch_cbp(2021)
  expect_identical(calls, 2)
})

test_that("year checks reject bad input", {
  expect_error(fetch_cbp(1990), "between 1998")
  expect_error(fetch_efsy(2017), "between 1975 and 2016")
  expect_error(fetch_cbp(2020.5), "whole years")
})
