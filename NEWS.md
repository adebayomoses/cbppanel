# cbppanel 0.1.0

* Initial CRAN submission.
* `fetch_efsy()` downloads the imputed, NAICS-harmonised county employment
  panel of Eckert, Fort, Schott and Yang (1975–2016), read in chunks to keep
  memory use low.
* `fetch_cbp()` downloads the published Census county files (1998 onward)
  without an API key, keeping total and three-digit manufacturing with
  suppression and noise flags.
* `cbp_county_panel()` combines the two into a county-by-year panel of total,
  energy-intensive and other manufacturing.
* `county_adjacency()` and `border_pairs()` build pairs of contiguous
  counties that straddle state borders (2010 and 2023 vintages).
* `build_border_panel()` stacks the pairs with outcomes and attaches RPS
  measures from rpspanel for each county's own and neighbouring state.
* Census employment cells that are suppressed (2017) or unpublished (2017
  onward) are filled by default so the published years line up with the
  imputed series; filled values are flagged in `emp_imputed`
  (`fill = FALSE` turns this off).
