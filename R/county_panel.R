#' Build a county-by-year manufacturing panel
#'
#' Combines [fetch_efsy()] and [fetch_cbp()] into one county-by-year panel of
#' manufacturing employment and establishments, with industries grouped into
#' total, energy-intensive and other manufacturing (and, optionally, the 21
#' three-digit subsectors).
#'
#' With `emp_source = "combined"` (the default), employment comes from the
#' imputed Eckert et al. series up to 2016 and from the published Census files
#' from 2017; the `emp_source` column records which. The two series are built
#' differently (imputation before 2017, noise infusion after), so use year
#' fixed effects and check results for a break at 2017.
#'
#' The published files leave gaps from 2017: in 2017 some cells are still
#' suppressed, and from 2017 cells with very few establishments are not
#' published at all. With `fill = TRUE` (the default for the combined
#' series), a suppressed or missing county total is interpolated between the
#' county's 2016 total and its published totals (carrying the last value
#' forward), and the gap between each county's total and its published
#' subsectors is shared across the unpublished subsectors in proportion to
#' the county's 2016 employment in them. Rows built from filled values have
#' `emp_imputed = TRUE`, so they can be dropped in a robustness check.
#' Establishment counts are never filled. With
#' `emp_source = "census"`, employment comes from the published files only
#' (1998 onward), and cells the Census Bureau suppressed are `NA`.
#' Establishment counts always come from the published files and are `NA`
#' before 1998.
#'
#' From 2022 the Census Bureau reports Connecticut by planning region instead
#' of county. These units do not match earlier years or the 2010 adjacency
#' file, so by default they are dropped.
#'
#' @param years Years to include (1975 onward).
#' @param states States to include (abbreviations, names or FIPS codes);
#'   `NULL` for all 50 states and DC.
#' @param energy_intensive Three-digit NAICS codes grouped as energy
#'   intensive. See [cbp_industries()].
#' @param emp_source `"combined"` or `"census"`.
#' @param detail If `TRUE`, also return each three-digit subsector.
#' @param fill Fill suppressed and unpublished Census employment cells from
#'   2017 (combined series only). See Details.
#' @param connecticut `"drop"` (default) or `"keep"` Connecticut planning
#'   regions (2022 onward).
#' @inheritParams fetch_efsy
#'
#' @return A data frame with one row per county, year and industry and
#'   columns `geoid`, `state`, `year`, `industry` (`"manufacturing"`,
#'   `"energy_intensive"`, `"other_manufacturing"`, or a three-digit code when
#'   `detail = TRUE`), `emp`, `est`, `emp_source` and `emp_imputed`
#'   (`TRUE` when the employment value includes filled Census cells).
#'   Counties with no
#'   manufacturing in an industry have zeros.
#' @export
#' @examplesIf interactive()
#' panel <- cbp_county_panel(2015:2022, states = c("NY", "PA"))
cbp_county_panel <- function(years = 1990:2022, states = NULL,
                             energy_intensive = default_energy_intensive(),
                             emp_source = c("combined", "census"),
                             detail = FALSE, fill = TRUE,
                             connecticut = c("drop", "keep"),
                             cache = TRUE, refresh = FALSE) {
  years <- as_years(years, 1975L)
  states <- resolve_states(states)
  emp_source <- match.arg(emp_source)
  connecticut <- match.arg(connecticut)
  check_naics3(energy_intensive, cbp_industries()$naics3)

  census_years <- years[years >= 1998L]
  if (emp_source == "census" && any(years < 1998L)) {
    cli::cli_abort(
      "With {.code emp_source = \"census\"}, {.arg years} must start in 1998."
    )
  }
  cbp <- if (length(census_years) > 0) {
    fetch_cbp(census_years, cache = cache, refresh = refresh)
  } else {
    cbp_empty()
  }
  fill <- isTRUE(fill) && emp_source == "combined" && any(years >= 2017L)
  efsy_years <- if (emp_source == "combined") years[years <= 2016L] else NULL
  # The 2016 imputed series anchors the fill
  if (fill) efsy_years <- sort(union(efsy_years, 2016L))
  efsy <- if (length(efsy_years) > 0) {
    fetch_efsy(efsy_years, cache = cache, refresh = refresh)
  } else {
    efsy_empty()
  }

  efsy$geoid <- recode_counties(efsy$geoid)
  cbp$geoid <- recode_counties(cbp$geoid)
  emp <- panel_emp(efsy, cbp, emp_source, fill)
  est <- panel_est(cbp)
  out <- panel_groups(emp, est, energy_intensive, detail)

  # Statewide "county unknown" records are not counties
  out <- out[substr(out$geoid, 3, 5) != "999", , drop = FALSE]
  out$state <- geoid_state(out$geoid)
  out <- out[!is.na(out$state) & out$state %in% states &
               out$year %in% years, , drop = FALSE]
  out <- handle_connecticut(out, connecticut)
  out <- out[order(out$geoid, out$year, out$industry),
             c("geoid", "state", "year", "industry", "emp", "est",
               "emp_source", "emp_imputed")]
  rownames(out) <- NULL
  class(out) <- c("cbp_panel", "data.frame")
  attr(out, "sources") <- c(
    if (nrow(efsy) > 0) "efsy",
    if (nrow(cbp) > 0) "census_cbp"
  )
  out
}

# Employment by geoid, year and naics3 (three-digit codes plus "unassigned"
# and the published total "31-33" for Census years), with the source used.
panel_emp <- function(efsy, cbp, emp_source, fill = FALSE) {
  census_emp_years <- if (emp_source == "combined") 2017L else 1998L
  cb <- cbp[cbp$year >= census_emp_years, , drop = FALSE]
  ef <- efsy
  ef$emp_source <- rep("efsy", nrow(ef))
  if (nrow(ef) > 0) {
    tot <- stats::aggregate(emp ~ geoid + year, data = ef, FUN = sum)
    tot$naics3 <- "31-33"
    tot$emp_source <- "efsy"
    ef <- rbind(ef[c("geoid", "year", "naics3", "emp", "emp_source")],
                tot[c("geoid", "year", "naics3", "emp", "emp_source")])
  } else {
    ef <- ef[c("geoid", "year", "naics3", "emp", "emp_source")]
  }
  ef$imputed <- rep(FALSE, nrow(ef))
  cb <- data.frame(geoid = cb$geoid, year = cb$year, naics3 = cb$naics3,
                   emp = cb$emp, stringsAsFactors = FALSE)
  if (fill) {
    base <- efsy[efsy$year == 2016L, c("geoid", "naics3", "emp"), drop = FALSE]
    cb <- fill_census_emp(cb, base)
  } else {
    cb$imputed <- rep(FALSE, nrow(cb))
  }
  cb$emp_source <- rep("census", nrow(cb))
  rbind(ef, cb[c("geoid", "year", "naics3", "emp", "emp_source", "imputed")])
}

panel_est <- function(cbp) {
  data.frame(geoid = cbp$geoid, year = cbp$year, naics3 = cbp$naics3,
             est = cbp$est, stringsAsFactors = FALSE)
}

# Collapse three-digit rows into total, energy-intensive and other
# manufacturing for every county-year that has any manufacturing record.
panel_groups <- function(emp, est, energy_intensive, detail) {
  cy <- unique(rbind(emp[c("geoid", "year")], est[c("geoid", "year")]))
  if (nrow(cy) == 0) {
    return(data.frame(geoid = character(), year = integer(),
                      industry = character(), emp = numeric(),
                      est = integer(), emp_source = character(),
                      emp_imputed = logical(), stringsAsFactors = FALSE))
  }
  key <- paste(cy$geoid, cy$year)
  src <- unique(emp[c("geoid", "year", "emp_source")])
  emp_src <- src$emp_source[match(key, paste(src$geoid, src$year))]
  # County-years seen only in the establishment data: employment source is
  # whichever source covers that year
  by_year <- unique(src[c("year", "emp_source")])
  emp_src[is.na(emp_src)] <- by_year$emp_source[
    match(cy$year[is.na(emp_src)], by_year$year)
  ]
  est_years <- unique(est$year)

  pick <- function(df, var, codes) {
    sub <- df[df$naics3 %in% codes, , drop = FALSE]
    if (nrow(sub) == 0) {
      return(rep(if (length(codes) == 1) NA_real_ else 0, length(key)))
    }
    # NA (suppressed) propagates; codes with no row count as zero
    s <- tapply(sub[[var]], paste(sub$geoid, sub$year), sum)
    v <- unname(s[key])
    if (length(codes) > 1) v[is.na(match(key, names(s)))] <- 0
    v
  }
  emp_tot <- pick(emp, "emp", "31-33")
  est_tot <- pick(est, "est", "31-33")
  emp_ei <- pick(emp, "emp", energy_intensive)
  est_ei <- pick(est, "est", energy_intensive)
  # County-years with no total row have no manufacturing at all
  no_emp_tot <- is.na(match(key, paste(emp$geoid, emp$year)[emp$naics3 ==
                                                               "31-33"]))
  emp_tot[no_emp_tot & !is.na(emp_src)] <- 0
  no_est_tot <- is.na(match(key, paste(est$geoid, est$year)[est$naics3 ==
                                                               "31-33"]))
  est_tot[no_est_tot & cy$year %in% est_years] <- 0
  # Establishments are unknown in years without published files
  no_est <- !cy$year %in% est_years
  est_ei[no_est] <- NA

  imp <- function(codes) {
    sub <- emp[emp$naics3 %in% codes & emp$imputed, , drop = FALSE]
    key %in% paste(sub$geoid, sub$year)
  }
  imp_tot <- imp("31-33")
  imp_ei <- imp(energy_intensive)

  make <- function(ind, e, s, i) {
    data.frame(geoid = cy$geoid, year = cy$year, industry = ind, emp = e,
               est = s, emp_source = emp_src, emp_imputed = i,
               stringsAsFactors = FALSE)
  }
  out <- rbind(
    make("manufacturing", emp_tot, est_tot, imp_tot),
    make("energy_intensive", emp_ei, est_ei, imp_ei),
    make("other_manufacturing", pmax(emp_tot - emp_ei, 0),
         pmax(est_tot - est_ei, 0L), imp_tot | imp_ei)
  )
  if (detail) {
    codes <- cbp_industries()$naics3
    det <- lapply(codes, function(cd) {
      e <- pick(emp, "emp", c(cd, "__none__"))
      s <- pick(est, "est", c(cd, "__none__"))
      s[no_est] <- NA
      make(cd, e, s, imp(cd))
    })
    out <- rbind(out, do.call(rbind, det))
  }
  out$est <- as.integer(out$est)
  out
}

handle_connecticut <- function(out, connecticut) {
  regions <- substr(out$geoid, 1, 2) == "09" &
    as.integer(substr(out$geoid, 3, 5)) >= 100L
  if (connecticut == "drop" && any(regions)) {
    yrs <- sort(unique(out$year[regions]))
    cli::cli_inform(c(
      i = paste0("Dropped Connecticut planning regions in {yrs}: they ",
                 "replace counties from 2022 and do not match earlier years."),
      i = "Use {.code connecticut = \"keep\"} to keep them."
    ))
    out <- out[!regions, , drop = FALSE]
  }
  out
}

#' @export
print.cbp_panel <- function(x, n = 6, ...) {
  cli::cli_text(
    "County manufacturing panel: {length(unique(x$geoid))} counties, ",
    "{min(x$year)}-{max(x$year)}, {nrow(x)} rows."
  )
  print(utils::head(as.data.frame(x), n), ...)
  invisible(x)
}
