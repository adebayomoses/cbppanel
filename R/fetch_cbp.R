#' Download published County Business Patterns manufacturing data
#'
#' Retrieves the Census Bureau's county County Business Patterns files and
#' keeps total manufacturing (NAICS 31-33) and the three-digit manufacturing
#' subsectors. No API key is needed.
#'
#' Before 2017 the Census Bureau suppresses employment in cells that could
#' disclose individual businesses; those cells are returned with `emp = NA`
#' and a letter in `emp_flag` giving the employment size range. From 2017 the
#' Census Bureau adds noise instead of suppressing, so every published cell
#' has a value and `emp_flag` gives the noise level (`"G"` low, `"H"` medium,
#' `"J"` high), but cells with very few establishments are not published at
#' all. Establishment counts are never suppressed.
#'
#' @param years Years to download (1998 onward, the NAICS-based files).
#' @inheritParams fetch_efsy
#'
#' @return A data frame with columns `geoid`, `year`, `naics3` (`"31-33"` for
#'   total manufacturing, otherwise the three-digit code), `emp`, `est`
#'   (number of establishments), `emp_flag` and `source` (`"census"`). Years
#'   that fail to download are skipped with a warning.
#' @export
#' @examplesIf interactive()
#' cbp <- fetch_cbp(2021:2022)
fetch_cbp <- function(years, cache = TRUE, refresh = FALSE) {
  years <- as_years(years, 1998L)
  pieces <- lapply(years, function(y) {
    tryCatch(
      with_cache(paste0("census_cbp_county_manuf_", y, "_v1"), "census_cbp",
                 cache = cache, refresh = refresh,
                 fetch = function() cbp_download(y)),
      cbppanel_http_error = function(e) {
        cli::cli_warn("Skipping CBP {y}: {conditionMessage(e)}")
        NULL
      }
    )
  })
  pieces <- Filter(Negate(is.null), pieces)
  if (length(pieces) == 0) {
    return(cbp_empty())
  }
  out <- do.call(rbind, pieces)
  rownames(out) <- NULL
  attr(out, "cbp_source") <- "census_cbp"
  attr(out, "cbp_retrieved") <- attr(pieces[[1]], "cbp_retrieved")
  out
}

cbp_url <- function(year) {
  sprintf(
    "https://www2.census.gov/programs-surveys/cbp/datasets/%d/cbp%sco.zip",
    as.integer(year), yy(year)
  )
}

cbp_download <- function(year) {
  zip <- tempfile(fileext = ".zip")
  on.exit(unlink(zip), add = TRUE)
  download_file(cbp_url(year), zip, paste("County Business Patterns", year))
  inner <- utils::unzip(zip, list = TRUE)$Name
  inner <- inner[grepl("\\.txt$", inner)][1]
  con <- unz(zip, inner, open = "r")
  on.exit(close(con), add = TRUE, after = FALSE)
  cbp_parse(con, year)
}

# Parse a Census county CBP file from an open connection, keeping total
# manufacturing and three-digit manufacturing rows.
cbp_parse <- function(con, year) {
  header <- gsub('"', "", strsplit(readLines(con, n = 1), ",",
                                   fixed = TRUE)[[1]])
  header <- tolower(trimws(header))
  need <- c("fipstate", "fipscty", "naics", "emp", "est")
  if (!all(need %in% header)) {
    cli::cli_abort("Unexpected columns in the CBP {year} county file.")
  }
  pos <- match("naics", header)
  pattern <- paste0("^", strrep("[^,]*,", pos - 1L),
                    "\"?(31----|3[123][0-9]///)\"?,")
  lines <- character()
  repeat {
    x <- readLines(con, n = 5e5)
    if (length(x) == 0) break
    lines <- c(lines, x[grepl(pattern, x)])
  }
  if (length(lines) == 0) {
    return(cbp_empty())
  }
  d <- utils::read.csv(text = lines, header = FALSE, col.names = header,
                       colClasses = "character", na.strings = character())
  emp <- suppressWarnings(as.numeric(d$emp))
  flag <- if ("empflag" %in% names(d)) trimws(d$empflag) else rep("", nrow(d))
  noise <- if ("emp_nf" %in% names(d)) trimws(d$emp_nf) else rep("", nrow(d))
  suppressed <- nzchar(flag) | noise == "D"
  emp[suppressed] <- NA_real_
  naics <- trimws(d$naics)
  out <- data.frame(
    geoid = make_geoid(d$fipstate, d$fipscty),
    year = as.integer(year),
    naics3 = ifelse(naics == "31----", "31-33", substr(naics, 1, 3)),
    emp = emp,
    est = as.integer(d$est),
    emp_flag = ifelse(nzchar(flag), flag, noise),
    source = "census",
    stringsAsFactors = FALSE
  )
  # Drop statewide "999" (unknown county) records
  out <- out[substr(out$geoid, 3, 5) != "999", , drop = FALSE]
  out[order(out$geoid, out$naics3), , drop = FALSE]
}

cbp_empty <- function() {
  data.frame(geoid = character(), year = integer(), naics3 = character(),
             emp = numeric(), est = integer(), emp_flag = character(),
             source = character(), stringsAsFactors = FALSE)
}
