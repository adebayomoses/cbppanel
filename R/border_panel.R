#' Build a cross-state border-pair panel with RPS measures
#'
#' Stacks every pair of contiguous counties that straddle a state border
#' (see [border_pairs()]) with the county manufacturing panel (see
#' [cbp_county_panel()]) and attaches state Renewable Portfolio Standard
#' measures from [rpspanel::rps_stringency()] for each county's own state and
#' for its neighbour's state.
#'
#' Each county appears once for every border pair it belongs to, the usual
#' stacking for contiguous-county designs: compare the two counties of a pair
#' in the same year with pair-by-year fixed effects, and cluster standard
#' errors by state and by `border`.
#'
#' A county that has no manufacturing record in a year gets zero employment
#' and establishments if it has a record in some other year, and `NA`
#' otherwise (for example when its code did not exist yet).
#'
#' @param years Years to include.
#' @param industries Industries to keep: any of `"manufacturing"`,
#'   `"energy_intensive"`, `"other_manufacturing"` and the three-digit codes
#'   in [cbp_industries()].
#' @param vintage County adjacency vintage, see [county_adjacency()].
#' @param states Keep pairs with at least one county in these states; `NULL`
#'   for all.
#' @param rps_methods RPS measures to attach, passed to
#'   [rpspanel::rps_stringency()] as `method`.
#' @param adopt_from Year from which RPS adoption is 1: `"enactment"` or
#'   `"first_compliance"`.
#' @param panel Optional result of [cbp_county_panel()] to use instead of
#'   building one.
#' @param ... Further arguments passed to [rpspanel::rps_stringency()].
#' @inheritParams cbp_county_panel
#'
#' @return A data frame with columns `pair_id`, `border`, `side`, `geoid`,
#'   `state`, `neighbor_geoid`, `neighbor_state`, `year`, `industry`, `emp`,
#'   `est`, `emp_source`, `emp_imputed`, the RPS measures for the county's own state (such
#'   as `rps_adoption`) and the same measures for the neighbour's state with
#'   the prefix `nbr_`.
#' @export
#' @examplesIf interactive()
#' bp <- build_border_panel(2010:2022, states = c("NY", "PA"))
build_border_panel <- function(years = 1990:2022,
                               industries = c("manufacturing",
                                              "energy_intensive",
                                              "other_manufacturing"),
                               vintage = c("2010", "2023"), states = NULL,
                               rps_methods = c("adoption", "nominal",
                                               "coverage_adjusted"),
                               adopt_from = c("enactment",
                                              "first_compliance"),
                               energy_intensive = default_energy_intensive(),
                               emp_source = c("combined", "census"),
                               fill = TRUE, panel = NULL, cache = TRUE, refresh = FALSE,
                               ...) {
  years <- as_years(years, 1975L)
  vintage <- match.arg(vintage)
  adopt_from <- match.arg(adopt_from)
  emp_source <- match.arg(emp_source)
  valid <- c("manufacturing", "energy_intensive", "other_manufacturing",
             cbp_industries()$naics3)
  bad <- setdiff(industries, valid)
  if (length(bad) > 0) {
    cli::cli_abort("Unknown {.arg industries}: {.val {bad}}.")
  }
  pairs <- border_pairs(vintage, states, cache = cache, refresh = refresh)
  if (is.null(panel)) {
    panel <- cbp_county_panel(
      years, energy_intensive = energy_intensive, emp_source = emp_source,
      detail = any(grepl("^3", industries)), fill = fill,
      connecticut = if (vintage == "2010") "drop" else "keep",
      cache = cache, refresh = refresh
    )
  }
  stacked <- stack_pairs(pairs)
  out <- attach_outcomes(stacked, panel, years, industries)
  rps <- rpspanel::rps_stringency(years, method = rps_methods,
                                  adopt_from = adopt_from, ...)
  out <- attach_rps(out, rps)
  out <- out[order(out$border, out$pair_id, out$side, out$year,
                   out$industry), , drop = FALSE]
  rownames(out) <- NULL
  out
}

# One row per county and pair: side "a" and side "b".
stack_pairs <- function(pairs) {
  a <- data.frame(pair_id = pairs$pair_id, border = pairs$border, side = "a",
                  geoid = pairs$geoid_a, state = pairs$state_a,
                  neighbor_geoid = pairs$geoid_b,
                  neighbor_state = pairs$state_b, stringsAsFactors = FALSE)
  b <- data.frame(pair_id = pairs$pair_id, border = pairs$border, side = "b",
                  geoid = pairs$geoid_b, state = pairs$state_b,
                  neighbor_geoid = pairs$geoid_a,
                  neighbor_state = pairs$state_a, stringsAsFactors = FALSE)
  rbind(a, b)
}

attach_outcomes <- function(stacked, panel, years, industries) {
  grid <- expand.grid(i = seq_len(nrow(stacked)), year = years,
                      industry = industries, stringsAsFactors = FALSE)
  out <- cbind(stacked[grid$i, , drop = FALSE],
               year = grid$year, industry = grid$industry)
  p <- as.data.frame(panel)
  p <- p[p$industry %in% industries & p$year %in% years, , drop = FALSE]
  k_out <- paste(out$geoid, out$year, out$industry)
  k_p <- paste(p$geoid, p$year, p$industry)
  m <- match(k_out, k_p)
  out$emp <- p$emp[m]
  out$est <- p$est[m]
  out$emp_source <- p$emp_source[m]
  out$emp_imputed <- p$emp_imputed[m]
  # Zero for county-years without a manufacturing record, unless the county
  # was retired or redrawn that year (such as Connecticut from 2022)
  absent <- is.na(m)
  gone <- rep(FALSE, nrow(out))
  if (any(absent)) {
    u <- unique(out[absent, c("geoid", "year")])
    r <- u[retired(u$geoid, u$year), , drop = FALSE]
    gone <- absent & paste(out$geoid, out$year) %in% paste(r$geoid, r$year)
  }
  absent <- absent & !gone
  out$emp[absent] <- 0
  out$emp_imputed[absent] <- FALSE
  est_years <- unique(p$year[!is.na(p$est)])
  out$est[absent & out$year %in% est_years] <- 0L
  src <- unique(p[c("year", "emp_source")])
  out$emp_source[absent] <- src$emp_source[match(out$year[absent], src$year)]
  out
}

attach_rps <- function(out, rps) {
  vars <- setdiff(names(rps), c("state", "year"))
  own <- match(paste(out$state, out$year), paste(rps$state, rps$year))
  nbr <- match(paste(out$neighbor_state, out$year),
               paste(rps$state, rps$year))
  for (v in vars) {
    out[[v]] <- rps[[v]][own]
  }
  for (v in vars) {
    out[[paste0("nbr_", v)]] <- rps[[v]][nbr]
  }
  out
}
