#' cbppanel: county manufacturing panels and cross-state border pairs
#'
#' Builds county-by-year panels of manufacturing employment and
#' establishments from County Business Patterns, and pairs of contiguous
#' counties on opposite sides of state borders with state Renewable
#' Portfolio Standard measures attached.
#'
#' Main functions:
#' * [cbp_county_panel()]: county manufacturing panel.
#' * [build_border_panel()]: stacked border-pair panel with RPS measures.
#' * [fetch_efsy()], [fetch_cbp()]: the underlying downloads.
#' * [county_adjacency()], [border_pairs()]: county neighbours.
#' * [cbp_industries()], [cbp_sources()]: industries and data sources.
#'
#' @keywords internal
"_PACKAGE"
