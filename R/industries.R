#' Manufacturing industries used by cbppanel
#'
#' The 21 three-digit NAICS manufacturing subsectors, with a flag for the
#' default energy-intensive group: paper (322), petroleum and coal products
#' (324), chemicals (325), non-metallic mineral products (327) and primary
#' metals (331).
#'
#' @param energy_intensive Three-digit NAICS codes to flag as energy
#'   intensive.
#' @return A data frame with columns `naics3`, `label` and
#'   `energy_intensive`.
#' @export
#' @examples
#' cbp_industries()
cbp_industries <- function(energy_intensive = default_energy_intensive()) {
  out <- data.frame(
    naics3 = c("311", "312", "313", "314", "315", "316", "321", "322",
               "323", "324", "325", "326", "327", "331", "332", "333",
               "334", "335", "336", "337", "339"),
    label = c("Food", "Beverage and tobacco products", "Textile mills",
              "Textile product mills", "Apparel", "Leather products",
              "Wood products", "Paper", "Printing", "Petroleum and coal products",
              "Chemicals", "Plastics and rubber products",
              "Non-metallic mineral products", "Primary metals",
              "Fabricated metal products", "Machinery",
              "Computer and electronic products",
              "Electrical equipment and appliances",
              "Transportation equipment", "Furniture",
              "Miscellaneous manufacturing"),
    stringsAsFactors = FALSE
  )
  check_naics3(energy_intensive, out$naics3)
  out$energy_intensive <- out$naics3 %in% energy_intensive
  out
}

default_energy_intensive <- function() c("322", "324", "325", "327", "331")

check_naics3 <- function(codes, valid) {
  codes <- as.character(codes)
  bad <- setdiff(codes, valid)
  if (length(bad) > 0) {
    cli::cli_abort(c(
      "{.arg energy_intensive} must contain three-digit manufacturing NAICS codes.",
      x = "Not recognised: {.val {bad}}."
    ))
  }
  invisible(codes)
}
