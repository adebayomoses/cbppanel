#' County adjacency from the Census Bureau
#'
#' Downloads and parses the Census Bureau county adjacency file, which lists
#' every county and the counties that touch it.
#'
#' The `"2010"` vintage uses the county boundaries in force for most of the
#' County Business Patterns data, including the eight historical Connecticut
#' counties. The `"2023"` vintage uses current boundaries, where Connecticut
#' is divided into nine planning regions.
#'
#' @param vintage `"2010"` or `"2023"`.
#' @inheritParams fetch_efsy
#'
#' @return A data frame with columns `geoid`, `name`, `neighbor_geoid` and
#'   `neighbor_name`, excluding each county's listing of itself.
#' @export
#' @examplesIf interactive()
#' adj <- county_adjacency()
county_adjacency <- function(vintage = c("2010", "2023"), cache = TRUE,
                             refresh = FALSE) {
  vintage <- match.arg(vintage)
  out <- with_cache(paste0("census_county_adjacency_", vintage, "_v1"),
             "census_adjacency", cache = cache, refresh = refresh,
             fetch = function() {
               f <- tempfile(fileext = ".txt")
               on.exit(unlink(f), add = TRUE)
               download_file(adjacency_url(vintage), f,
                             paste("the", vintage, "county adjacency file"))
               lines <- readLines(f, encoding = "latin1", warn = FALSE)
               if (vintage == "2010") {
                 parse_adjacency_2010(lines)
               } else {
                 parse_adjacency_pipe(lines)
               }
             })
  # Renamed counties take their current code (also covers cached files)
  out$geoid <- recode_counties(out$geoid)
  out$neighbor_geoid <- recode_counties(out$neighbor_geoid)
  out
}

adjacency_url <- function(vintage) {
  paste0("https://www2.census.gov/geo/docs/reference/county_adjacency/",
         "county_adjacency", vintage, ".txt")
}

# 2010 format: tab-separated, the county is named only on its first line and
# continuation lines start with two empty fields.
parse_adjacency_2010 <- function(lines) {
  lines <- lines[nzchar(trimws(lines))]
  f <- strsplit(lines, "\t", fixed = TRUE)
  get <- function(i) vapply(f, function(x) {
    if (length(x) >= i) gsub('"', "", trimws(x[i])) else ""
  }, "")
  name <- get(1)
  geoid <- get(2)
  # Fill the county down over its continuation lines
  idx <- cumsum(nzchar(geoid))
  first <- which(nzchar(geoid))
  out <- data.frame(
    geoid = geoid[first][idx],
    name = name[first][idx],
    neighbor_geoid = get(4),
    neighbor_name = get(3),
    stringsAsFactors = FALSE
  )
  tidy_adjacency(out)
}

# 2023+ format: pipe-separated with a header row.
parse_adjacency_pipe <- function(lines) {
  lines <- lines[nzchar(trimws(lines))]
  f <- strsplit(lines[-1], "|", fixed = TRUE)
  out <- data.frame(
    geoid = vapply(f, `[`, "", 2),
    name = vapply(f, `[`, "", 1),
    neighbor_geoid = vapply(f, `[`, "", 4),
    neighbor_name = vapply(f, `[`, "", 3),
    stringsAsFactors = FALSE
  )
  tidy_adjacency(out)
}

tidy_adjacency <- function(out) {
  out <- out[grepl("^[0-9]{5}$", out$geoid) &
               grepl("^[0-9]{5}$", out$neighbor_geoid) &
               out$geoid != out$neighbor_geoid, , drop = FALSE]
  out <- unique(out)
  rownames(out) <- NULL
  out
}

#' Pairs of contiguous counties on opposite sides of a state border
#'
#' Keeps the pairs from [county_adjacency()] whose two counties are in
#' different states, once per pair. Each pair belongs to a border segment
#' (for example `"NY-PA"`), which is useful for clustering standard errors.
#'
#' @param states Keep pairs with at least one county in these states; `NULL`
#'   for all 50 states and DC.
#' @inheritParams county_adjacency
#'
#' @return A data frame with columns `pair_id`, `border`, `geoid_a`,
#'   `state_a`, `geoid_b` and `state_b`, where state `a` comes first
#'   alphabetically. Pairs involving territories are excluded.
#' @export
#' @examplesIf interactive()
#' pairs <- border_pairs(states = "PA")
border_pairs <- function(vintage = c("2010", "2023"), states = NULL,
                         cache = TRUE, refresh = FALSE) {
  vintage <- match.arg(vintage)
  states <- resolve_states(states)
  adj <- county_adjacency(vintage, cache = cache, refresh = refresh)
  make_border_pairs(adj, states)
}

make_border_pairs <- function(adj, states = cbp_states()$state) {
  s1 <- geoid_state(adj$geoid)
  s2 <- geoid_state(adj$neighbor_geoid)
  keep <- !is.na(s1) & !is.na(s2) & s1 != s2
  adj <- adj[keep, , drop = FALSE]
  s1 <- s1[keep]
  s2 <- s2[keep]
  # Order each pair so state a comes first alphabetically (ties by GEOID)
  swap <- s1 > s2 | (s1 == s2 & adj$geoid > adj$neighbor_geoid)
  ga <- ifelse(swap, adj$neighbor_geoid, adj$geoid)
  gb <- ifelse(swap, adj$geoid, adj$neighbor_geoid)
  sa <- ifelse(swap, s2, s1)
  sb <- ifelse(swap, s1, s2)
  out <- unique(data.frame(geoid_a = ga, state_a = sa, geoid_b = gb,
                           state_b = sb, stringsAsFactors = FALSE))
  out <- out[out$state_a %in% states | out$state_b %in% states, ,
             drop = FALSE]
  out <- out[order(out$state_a, out$state_b, out$geoid_a, out$geoid_b), ,
             drop = FALSE]
  out$border <- paste(out$state_a, out$state_b, sep = "-")
  out$pair_id <- paste(out$geoid_a, out$geoid_b, sep = "-")
  rownames(out) <- NULL
  out[c("pair_id", "border", "geoid_a", "state_a", "geoid_b", "state_b")]
}
