fake_efsy <- function(years, ...) {
  out <- data.frame(
    geoid = c("01001", "01001", "01001", "36015", "42015"),
    year = 2016L,
    naics3 = c("311", "322", "unassigned", "333", "331"),
    emp = c(100, 40, 10, 50, 80),
    source = "efsy", stringsAsFactors = FALSE
  )
  out[out$year %in% years, ]
}

fake_cbp <- function(years, ...) {
  out <- data.frame(
    geoid = c("01001", "01001", "01001", "01001", "01001", "01001",
              "36015", "09110"),
    year = c(2016L, 2016L, 2016L, 2017L, 2017L, 2017L, 2017L, 2022L),
    naics3 = c("31-33", "311", "322", "31-33", "311", "325", "31-33",
               "31-33"),
    emp = c(155, NA, 40, 160, 90, 30, 55, 10),
    est = c(10L, 6L, 2L, 11L, 6L, 3L, 4L, 1L),
    emp_flag = "", source = "census", stringsAsFactors = FALSE
  )
  out[out$year %in% years, ]
}

test_that("combined panel uses EFSY to 2016 and Census from 2017", {
  local_mocked_bindings(fetch_efsy = fake_efsy, fetch_cbp = fake_cbp)
  p <- cbp_county_panel(2016:2017, states = c("AL", "NY", "PA"))
  expect_s3_class(p, "cbp_panel")
  al16 <- p[p$geoid == "01001" & p$year == 2016, ]
  expect_identical(al16$emp[al16$industry == "manufacturing"], 150)
  expect_identical(al16$emp[al16$industry == "energy_intensive"], 40)
  expect_identical(al16$emp[al16$industry == "other_manufacturing"], 110)
  expect_identical(al16$est[al16$industry == "manufacturing"], 10L)
  expect_identical(unique(al16$emp_source), "efsy")
  al17 <- p[p$geoid == "01001" & p$year == 2017, ]
  expect_identical(al17$emp[al17$industry == "manufacturing"], 160)
  # 160 - (90 + 30) = 40 unpublished, all to 322 (the only 2016 share left)
  expect_identical(al17$emp[al17$industry == "energy_intensive"], 70)
  expect_true(al17$emp_imputed[al17$industry == "energy_intensive"])
  expect_false(al17$emp_imputed[al17$industry == "manufacturing"])
  expect_identical(unique(al17$emp_source), "census")
  # PA county has EFSY data in 2016 but no Census record in 2017: carried
  pa17 <- p[p$geoid == "42015" & p$year == 2017, ]
  expect_identical(pa17$emp[pa17$industry == "manufacturing"], 80)
  expect_true(all(pa17$emp_imputed[pa17$industry != "other_manufacturing"]))
  expect_false(any(p$emp_imputed[p$year == 2016]))

  nf <- cbp_county_panel(2016:2017, states = c("AL", "NY", "PA"), fill = FALSE)
  al17 <- nf[nf$geoid == "01001" & nf$year == 2017, ]
  expect_identical(al17$emp[al17$industry == "energy_intensive"], 30)
  expect_identical(nrow(nf[nf$geoid == "42015" & nf$year == 2017, ]), 0L)
  expect_false(any(nf$emp_imputed))
})

test_that("fill interpolates suppressed totals and shares the gap", {
  base <- data.frame(geoid = c("01001", "01001", "02261"),
                     naics3 = c("311", "331", "311"), emp = c(60, 40, 10),
                     stringsAsFactors = FALSE)
  cb <- data.frame(
    geoid = c("01001", "01001", "01001", "01001"),
    year = c(2017L, 2017L, 2018L, 2018L),
    naics3 = c("31-33", "311", "31-33", "311"),
    emp = c(NA, NA, 300, 150), stringsAsFactors = FALSE
  )
  f <- fill_census_emp(cb, base)
  t17 <- f[f$geoid == "01001" & f$year == 2017 & f$naics3 == "31-33", ]
  expect_identical(t17$emp, 200)  # midway between 100 (2016) and 300
  expect_true(t17$imputed)
  s17 <- f[f$geoid == "01001" & f$year == 2017 & f$naics3 != "31-33", ]
  expect_equal(sum(s17$emp), 200)
  expect_equal(s17$emp[s17$naics3 == "331"], 80)
  # 2018: 311 published at 150; the other 150 goes to 331
  s18 <- f[f$geoid == "01001" & f$year == 2018 & f$naics3 == "331", ]
  expect_equal(s18$emp, 150)
  expect_false(f$imputed[f$geoid == "01001" & f$year == 2018 &
                         f$naics3 == "311"])
  # 02261 is carried in 2017-18 but not after it was split in 2019
  expect_identical(retired("02261", 2017:2019), c(FALSE, FALSE, TRUE))
  expect_identical(retired("09001", c(2021L, 2022L)), c(FALSE, TRUE))
})

test_that("census-only panel keeps suppressed cells as NA", {
  local_mocked_bindings(fetch_efsy = fake_efsy, fetch_cbp = fake_cbp)
  p <- cbp_county_panel(2016:2017, states = "AL", emp_source = "census",
                        detail = TRUE)
  al16 <- p[p$year == 2016, ]
  expect_identical(al16$emp[al16$industry == "manufacturing"], 155)
  expect_true(is.na(al16$emp[al16$industry == "311"]))
  expect_identical(al16$emp[al16$industry == "331"], 0)
})

test_that("establishments are NA before 1998 and Connecticut regions drop", {
  local_mocked_bindings(
    fetch_efsy = function(years, ...) {
      data.frame(geoid = "01001", year = 1997L, naics3 = "311", emp = 5,
                 source = "efsy", stringsAsFactors = FALSE)
    },
    fetch_cbp = fake_cbp
  )
  p <- cbp_county_panel(1997, states = "AL")
  expect_true(all(is.na(p$est)))
  expect_message(p22 <- cbp_county_panel(2022, states = "CT"),
                 "planning regions")
  expect_identical(nrow(p22), 0L)
  kept <- cbp_county_panel(2022, states = "CT", connecticut = "keep")
  expect_identical(unique(kept$geoid), "09110")
})

test_that("input checks", {
  expect_error(cbp_county_panel(1990, emp_source = "census"), "1998")
  expect_error(cbp_industries("999"), "Not recognised")
  expect_error(resolve_states("Atlantis"), "Unknown state")
  expect_identical(resolve_states(c("ny", "Texas", "6")), c("NY", "TX", "CA"))
})

test_that("border panel stacks pairs and attaches RPS for both sides", {
  local_mocked_bindings(
    fetch_efsy = fake_efsy, fetch_cbp = fake_cbp,
    border_pairs = function(...) {
      make_border_pairs(parse_adjacency_2010(adj_2010_lines))
    }
  )
  bp <- build_border_panel(2016:2017, industries = "manufacturing")
  expect_identical(nrow(bp), 4L)
  expect_setequal(bp$geoid, c("36015", "42015"))
  ny <- bp[bp$geoid == "36015" & bp$year == 2016, ]
  expect_identical(ny$emp, 50)
  expect_identical(ny$neighbor_state, "PA")
  expect_true(all(c("rps_adoption", "nbr_rps_adoption") %in% names(bp)))
  # PA county has 2016 employment and no 2017 record: carried and flagged
  pa17 <- bp[bp$geoid == "42015" & bp$year == 2017, ]
  expect_identical(pa17$emp, 80)
  expect_true(pa17$emp_imputed)
  # Without the fill, a county-year without a record is a zero
  bp0 <- build_border_panel(2016:2017, industries = "manufacturing",
                            fill = FALSE)
  pa17 <- bp0[bp0$geoid == "42015" & bp0$year == 2017, ]
  expect_identical(pa17$emp, 0)
  expect_identical(pa17$est, 0L)
  expect_false(pa17$emp_imputed)
  expect_identical(
    bp$nbr_rps_adoption[bp$geoid == "36015"],
    bp$rps_adoption[bp$geoid == "42015"][order(bp$year[bp$geoid == "42015"])]
  )
  expect_error(build_border_panel(2016, industries = "steel"), "Unknown")
})

test_that("border outcomes: zero when absent, NA when a county was redrawn", {
  stacked <- data.frame(pair_id = "p", border = "CT-NY", side = c("a", "b"),
                        geoid = c("09001", "36119"), state = c("CT", "NY"),
                        neighbor_geoid = c("36119", "09001"),
                        neighbor_state = c("NY", "CT"),
                        stringsAsFactors = FALSE)
  panel <- data.frame(geoid = "09001", year = 2021L,
                      industry = "manufacturing", emp = 5, est = 1L,
                      emp_source = "census", emp_imputed = FALSE,
                      stringsAsFactors = FALSE)
  o <- attach_outcomes(stacked, panel, 2021:2022, "manufacturing")
  expect_identical(o$emp[o$geoid == "36119"], c(0, 0))
  expect_true(is.na(o$emp[o$geoid == "09001" & o$year == 2022]))
  expect_identical(o$emp[o$geoid == "09001" & o$year == 2021], 5)
})

test_that("renamed counties get their current code", {
  expect_identical(recode_counties(c("46113", "02270", "01001")),
                   c("46102", "02158", "01001"))
})
