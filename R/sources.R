#' Data sources used by cbppanel
#'
#' Lists the data sources the package downloads, with citations, so they can
#' be reported in a paper's data section or replication files.
#'
#' @return A data frame with columns `source`, `description`, `years`,
#'   `url` and `citation`.
#' @export
#' @examples
#' cbp_sources()
cbp_sources <- function() {
  data.frame(
    source = c("efsy", "census_cbp", "census_adjacency", "rpspanel"),
    description = c(
      "Imputed county-by-industry employment, harmonised to 2012 NAICS",
      "County Business Patterns, county files",
      "County adjacency file",
      "State RPS adoption and stringency measures"
    ),
    years = c("1975-2016", "1998 onward", "2010 and 2023 vintages",
              "See rpspanel"),
    url = c(
      "https://fpeckert.me/cbp/",
      "https://www.census.gov/programs-surveys/cbp.html",
      "https://www.census.gov/geographies/reference-files/time-series/geo/county-adjacency.html",
      "https://CRAN.R-project.org/package=rpspanel"
    ),
    citation = c(
      paste0("Eckert, F., Fort, T. C., Schott, P. K., & Yang, N. J. (2021). ",
             "Imputing missing values in the US Census Bureau's County ",
             "Business Patterns. NBER Working Paper 26632."),
      "U.S. Census Bureau. County Business Patterns.",
      "U.S. Census Bureau. County Adjacency File.",
      paste0("Adebayo, M. (2026). rpspanel: US State Energy-Economy Panels ",
             "with Renewable Portfolio Standards. R package.")
    ),
    stringsAsFactors = FALSE
  )
}
