#' Download imputed county manufacturing employment (Eckert et al.)
#'
#' Retrieves the county-by-industry employment panel of Eckert, Fort, Schott
#' and Yang (2021), in which employment suppressed in the published County
#' Business Patterns is imputed and all years are mapped to 2012 NAICS codes.
#' Manufacturing employment is aggregated to three-digit NAICS subsectors.
#'
#' The source file is large (about 340 MB compressed, 1.3 GB uncompressed),
#' so the first call takes several minutes. It is read in chunks to keep
#' memory use low, and only the processed result (a few tens of MB) is
#' cached. Years 2017 and 2018 in the source are not imputed (the Census
#' Bureau changed its disclosure method in 2017) and are not returned; use
#' [fetch_cbp()] for 2017 onward.
#'
#' @param years Years to return, between 1975 and 2016.
#' @param cache Use and update the local cache (see [cbp_cache_dir()]).
#' @param refresh Download again even if a cached copy exists.
#' @param chunk_size Number of lines read at a time.
#'
#' @return A data frame with columns `geoid` (five-character county FIPS
#'   code), `year`, `naics3` (three-digit NAICS code, or `"unassigned"` for
#'   manufacturing employment the source could not assign to a subsector),
#'   `emp` (employment, imputed where the Census suppressed it) and `source`
#'   (`"efsy"`).
#' @references Eckert, F., Fort, T. C., Schott, P. K., & Yang, N. J. (2021).
#'   Imputing missing values in the US Census Bureau's County Business
#'   Patterns. NBER Working Paper 26632. \doi{10.3386/w26632}
#' @export
#' @examplesIf interactive()
#' efsy <- fetch_efsy(2010:2016)
fetch_efsy <- function(years = 1975:2016, cache = TRUE, refresh = FALSE,
                       chunk_size = 2e6) {
  years <- as_years(years, 1975L, 2016L)
  all <- with_cache("efsy_manufacturing_naics3_v1", "efsy",
                    cache = cache, refresh = refresh,
                    fetch = function() efsy_download(chunk_size))
  out <- all[all$year %in% years, , drop = FALSE]
  rownames(out) <- NULL
  attr(out, "cbp_source") <- attr(all, "cbp_source")
  attr(out, "cbp_retrieved") <- attr(all, "cbp_retrieved")
  out
}

efsy_url <- function() {
  paste0("https://github.com/fpeckert/website/releases/download/",
         "cbp-data/efsy_panel_naics.csv.zip")
}

efsy_download <- function(chunk_size) {
  zip <- tempfile(fileext = ".zip")
  on.exit(unlink(zip), add = TRUE)
  cli::cli_inform(c(
    i = "Downloading the imputed CBP panel (about 340 MB, one time only).",
    i = "Processing takes a few minutes; the result is cached."
  ))
  download_file(efsy_url(), zip, "the imputed CBP panel (Eckert et al.)")
  con <- unz(zip, "efsy_panel_naics.csv", open = "r")
  on.exit(close(con), add = TRUE, after = FALSE)
  efsy_aggregate(con, chunk_size)
}

# Read the EFSY long panel from an open connection, keep manufacturing rows
# (NAICS 31-33) and sum employment by county, year and three-digit code.
efsy_aggregate <- function(con, chunk_size = 2e6) {
  header <- strsplit(readLines(con, n = 1), ",", fixed = TRUE)[[1]]
  need <- c("fipstate", "fipscty", "naics12", "emp", "year")
  if (!all(need %in% header)) {
    cli::cli_abort("Unexpected columns in the imputed CBP panel.")
  }
  pos <- match("naics12", header)
  pattern <- paste0("^", strrep("[^,]*,", pos - 1L), "3[123]")
  classes <- rep("NULL", length(header))
  classes[match(need, header)] <- c("integer", "integer", "character",
                                    "numeric", "integer")
  acc <- list()
  repeat {
    x <- readLines(con, n = chunk_size)
    if (length(x) == 0) break
    x <- x[grepl(pattern, x)]
    if (length(x) == 0) next
    d <- utils::read.csv(text = x, header = FALSE, col.names = header,
                         colClasses = classes)
    acc[[length(acc) + 1L]] <- sum_by(
      d$emp, make_geoid(d$fipstate, d$fipscty), d$year,
      efsy_naics3(d$naics12)
    )
  }
  if (length(acc) == 0) {
    return(efsy_empty())
  }
  out <- do.call(rbind, acc)
  out <- sum_by(out$emp, out$geoid, out$year, out$naics3)
  out <- out[out$year <= 2016L, , drop = FALSE]
  out$source <- "efsy"
  out <- out[order(out$geoid, out$year, out$naics3), , drop = FALSE]
  rownames(out) <- NULL
  out
}

efsy_naics3 <- function(code) {
  n3 <- substr(code, 1, 3)
  n3[grepl("/", n3, fixed = TRUE)] <- "unassigned"
  n3
}

efsy_empty <- function() {
  data.frame(geoid = character(), year = integer(), naics3 = character(),
             emp = numeric(), source = character(), stringsAsFactors = FALSE)
}

# Sum `value` within groups defined by geoid, year and naics3.
sum_by <- function(value, geoid, year, naics3) {
  key <- paste(geoid, year, naics3, sep = "|")
  s <- rowsum(value, key, reorder = FALSE)
  k <- strsplit(rownames(s), "|", fixed = TRUE)
  data.frame(
    geoid = vapply(k, `[`, "", 1),
    year = as.integer(vapply(k, `[`, "", 2)),
    naics3 = vapply(k, `[`, "", 3),
    emp = unname(s[, 1]),
    stringsAsFactors = FALSE
  )
}
