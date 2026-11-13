#' US states and the District of Columbia
#'
#' Postal abbreviation, two-digit FIPS code and name for the 50 states and
#' the District of Columbia.
#'
#' @return A data frame with columns `state`, `state_fips` and `state_name`.
#' @export
#' @examples
#' head(cbp_states())
cbp_states <- function() {
  data.frame(
    state = c("AL", "AK", "AZ", "AR", "CA", "CO", "CT", "DE", "DC", "FL",
              "GA", "HI", "ID", "IL", "IN", "IA", "KS", "KY", "LA", "ME",
              "MD", "MA", "MI", "MN", "MS", "MO", "MT", "NE", "NV", "NH",
              "NJ", "NM", "NY", "NC", "ND", "OH", "OK", "OR", "PA", "RI",
              "SC", "SD", "TN", "TX", "UT", "VT", "VA", "WA", "WV", "WI",
              "WY"),
    state_fips = c("01", "02", "04", "05", "06", "08", "09", "10", "11",
                   "12", "13", "15", "16", "17", "18", "19", "20", "21",
                   "22", "23", "24", "25", "26", "27", "28", "29", "30",
                   "31", "32", "33", "34", "35", "36", "37", "38", "39",
                   "40", "41", "42", "44", "45", "46", "47", "48", "49",
                   "50", "51", "53", "54", "55", "56"),
    state_name = c("Alabama", "Alaska", "Arizona", "Arkansas", "California",
                   "Colorado", "Connecticut", "Delaware",
                   "District of Columbia", "Florida", "Georgia", "Hawaii",
                   "Idaho", "Illinois", "Indiana", "Iowa", "Kansas",
                   "Kentucky", "Louisiana", "Maine", "Maryland",
                   "Massachusetts", "Michigan", "Minnesota", "Mississippi",
                   "Missouri", "Montana", "Nebraska", "Nevada",
                   "New Hampshire", "New Jersey", "New Mexico", "New York",
                   "North Carolina", "North Dakota", "Ohio", "Oklahoma",
                   "Oregon", "Pennsylvania", "Rhode Island",
                   "South Carolina", "South Dakota", "Tennessee", "Texas",
                   "Utah", "Vermont", "Virginia", "Washington",
                   "West Virginia", "Wisconsin", "Wyoming"),
    stringsAsFactors = FALSE
  )
}

# Map the first two characters of a GEOID to a state abbreviation
# (NA for territories such as Puerto Rico).
geoid_state <- function(geoid) {
  s <- cbp_states()
  s$state[match(substr(geoid, 1, 2), s$state_fips)]
}

resolve_states <- function(states) {
  all <- cbp_states()
  if (is.null(states)) {
    return(all$state)
  }
  x <- toupper(trimws(as.character(states)))
  hit <- ifelse(x %in% all$state, x,
                all$state[match(x, toupper(all$state_name))])
  fips <- ifelse(grepl("^[0-9]{1,2}$", x),
                 sprintf("%02d", suppressWarnings(as.integer(x))), x)
  hit <- ifelse(is.na(hit), all$state[match(fips, all$state_fips)], hit)
  if (anyNA(hit)) {
    cli::cli_abort("Unknown state{?s}: {.val {states[is.na(hit)]}}.")
  }
  unique(hit)
}
