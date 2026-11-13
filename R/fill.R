# Fill Census employment cells that are suppressed (2017) or unpublished
# (2017 onward) so the published-file years line up with the imputed
# Eckert et al. series.
#
# `cb` holds Census rows (geoid, year, naics3, emp) for 2017 onward; `base`
# holds Eckert et al. 2016 rows (geoid, naics3, emp). Returns rows with the
# same columns plus `imputed`:
#
# 1. County totals ("31-33") that are suppressed or missing are filled by
#    linear interpolation between the county's 2016 total and its published
#    totals, carrying the last value forward at the end. Counties retired or
#    redrawn by the Census Bureau are not filled after they change.
# 2. Within each county-year, the gap between the total and the published
#    subsectors is shared across the unpublished subsectors in proportion to
#    the county's 2016 employment in them.
fill_census_emp <- function(cb, base) {
  codes <- cbp_industries()$naics3
  cb$imputed <- rep(FALSE, nrow(cb))
  if (nrow(cb) == 0) {
    return(cb)
  }
  base <- base[base$naics3 %in% codes, , drop = FALSE]
  base_tot <- tapply(base$emp, base$geoid, sum)
  tot <- fill_totals(cb[cb$naics3 == "31-33", , drop = FALSE], base_tot)

  # Published subsectors as a county-year x code matrix (NA = not published)
  sub <- cb[cb$naics3 %in% codes, , drop = FALSE]
  cy <- paste(tot$geoid, tot$year)
  P <- matrix(NA_real_, length(cy), length(codes), dimnames = list(cy, codes))
  ok <- !is.na(sub$emp) & paste(sub$geoid, sub$year) %in% cy
  P[cbind(paste(sub$geoid, sub$year)[ok], sub$naics3[ok])] <- sub$emp[ok]

  # 2016 shares by county
  B <- matrix(0, length(cy), length(codes), dimnames = list(cy, codes))
  if (nrow(base) > 0) {
    bs <- tapply(base$emp, list(base$geoid, base$naics3), sum)
    bs[is.na(bs)] <- 0
    rows <- match(tot$geoid, rownames(bs))
    cols <- match(codes, colnames(bs))
    take <- !is.na(rows)
    B[take, !is.na(cols)] <- bs[rows[take], cols[!is.na(cols)], drop = FALSE]
  }

  published <- rowSums(P, na.rm = TRUE)
  # A published subsector sum above the total wins
  tot$emp <- pmax(tot$emp, published)
  gap <- pmax(tot$emp - published, 0)
  B[!is.na(P)] <- 0
  w <- rowSums(B)
  A <- B / ifelse(w > 0, w, 1) * gap

  fill <- is.na(P) & A > 0
  idx <- which(fill, arr.ind = TRUE)
  allocated <- data.frame(
    geoid = tot$geoid[idx[, 1]], year = tot$year[idx[, 1]],
    naics3 = codes[idx[, 2]], emp = A[fill], imputed = rep(TRUE, nrow(idx)),
    stringsAsFactors = FALSE
  )
  kept <- sub[!is.na(sub$emp), c("geoid", "year", "naics3", "emp", "imputed"),
              drop = FALSE]
  out <- rbind(tot[c("geoid", "year", "naics3", "emp", "imputed")], kept,
               allocated)
  rownames(out) <- NULL
  out
}

fill_totals <- function(tot, base_tot) {
  years <- sort(unique(tot$year))
  geos <- union(tot$geoid, names(base_tot)[base_tot > 0])
  M <- matrix(NA_real_, length(geos), length(years),
              dimnames = list(geos, as.character(years)))
  M[cbind(tot$geoid, as.character(tot$year))] <- tot$emp
  filled <- M
  need <- which(rowSums(is.na(M)) > 0)
  for (i in need) {
    g <- geos[i]
    x <- years[!is.na(M[i, ])]
    y <- M[i, !is.na(M[i, ])]
    if (!is.na(base_tot[g])) {
      x <- c(2016L, x)
      y <- c(base_tot[[g]], y)
    }
    if (length(x) == 0) next
    target <- years[is.na(M[i, ]) & years > min(x) & !retired(g, years)]
    if (length(target) == 0) next
    v <- if (length(x) == 1) rep(y, length(target)) else
      stats::approx(x, y, xout = target, rule = 2)$y
    filled[i, as.character(target)] <- v
  }
  imputed <- is.na(M) & !is.na(filled)
  keep <- which(!is.na(filled), arr.ind = TRUE)
  data.frame(
    geoid = geos[keep[, 1]], year = years[keep[, 2]], naics3 = "31-33",
    emp = filled[keep], imputed = imputed[keep],
    stringsAsFactors = FALSE
  )
}

# County codes the Census Bureau retired or redrew, by first year affected.
# Vectorised over `geoid` and `years` (recycled).
retired <- function(geoid, years) {
  if (length(geoid) > 1) {
    n <- max(length(geoid), length(years))
    geoid <- rep_len(geoid, n)
    years <- rep_len(years, n)
    return(vapply(seq_len(n), function(i) retired(geoid[i], years[i]),
                  logical(1)))
  }
  changes <- c("02261" = 2019L, "51515" = 2013L)
  from <- if (geoid %in% names(changes)) changes[[geoid]] else Inf
  if (substr(geoid, 1, 2) == "09") from <- min(from, 2022L)
  years >= from
}

# County codes renamed without a change of boundary: old code = new code.
# Applied to every year so each county has one code throughout.
renamed_counties <- c("46113" = "46102", "02270" = "02158")

recode_counties <- function(geoid) {
  hit <- geoid %in% names(renamed_counties)
  geoid[hit] <- unname(renamed_counties[geoid[hit]])
  geoid
}
