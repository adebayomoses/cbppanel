# Figures for README.md, saved to man/figures/.
# Run from the package root: Rscript data-raw/readme_figures.R
# Builds the panels with the package (cached downloads), or reads saved copies
# if CBPPANEL_COUNTY / CBPPANEL_BORDER point to .rds files from
# cbp_county_panel(1990:2022) and build_border_panel(1990:2022).
suppressPackageStartupMessages({
  library(data.table)
  library(ggplot2)
  library(sf)
})
pkgload::load_all(".", quiet = TRUE)

read_or_build <- function(env, build) {
  f <- Sys.getenv(env)
  if (nzchar(f) && file.exists(f)) readRDS(f) else build()
}
county <- as.data.table(read_or_build("CBPPANEL_COUNTY",
                                      function() cbp_county_panel(1990:2022)))
border <- as.data.table(read_or_build("CBPPANEL_BORDER", function()
  build_border_panel(1990:2022, panel = county)))
dir.create("man/figures", showWarnings = FALSE, recursive = TRUE)

ink <- "grey20"
theme_readme <- theme_minimal(base_size = 11) +
  theme(panel.grid.minor = element_blank(),
        panel.grid.major.x = element_blank(),
        plot.title = element_text(face = "bold", colour = ink),
        plot.subtitle = element_text(colour = "grey35"),
        plot.caption = element_text(hjust = 0, colour = "grey40", size = 8),
        legend.position = "top", legend.justification = "left",
        legend.title = element_blank())

# ---- 1. National manufacturing employment by source ---------------------------
nat <- county[industry %in% c("energy_intensive", "other_manufacturing"),
              .(emp = sum(emp, na.rm = TRUE) / 1e6), by = .(year, industry)]
nat[, industry := factor(industry, c("other_manufacturing", "energy_intensive"),
                         c("Other manufacturing", "Energy-intensive"))]
g1 <- ggplot(nat, aes(year, emp, fill = industry)) +
  geom_area(colour = "white", linewidth = 0.3) +
  geom_vline(xintercept = 2016.5, linetype = "dashed", colour = ink) +
  annotate("text", x = 2016, y = 18.6, label = "Imputed CBP (EFSY)",
           hjust = 1, size = 3.2, colour = ink) +
  annotate("text", x = 2017, y = 18.6, label = "Census CBP",
           hjust = 0, size = 3.2, colour = ink) +
  scale_fill_manual(values = c("Other manufacturing" = "#9ecae1",
                               "Energy-intensive" = "#08519c")) +
  scale_x_continuous(breaks = seq(1990, 2020, 5), expand = c(0, 0)) +
  scale_y_continuous(limits = c(0, 19.5), expand = c(0, 0),
                     labels = function(x) paste0(x, "m")) +
  labs(title = "U.S. manufacturing employment, summed over counties",
       subtitle = "cbp_county_panel(1990:2022)", x = NULL, y = NULL,
       caption = paste("Energy-intensive: NAICS 322, 324, 325, 327, 331.",
                       "From 2017, suppressed and unpublished cells are",
                       "filled (fill = TRUE).")) +
  theme_readme
ggsave("man/figures/README-national.png", g1, width = 7.5, height = 4,
       dpi = 150, bg = "white")

# ---- 2. Map of cross-border county pairs --------------------------------------
states_sf <- st_as_sf(maps::map("state", plot = FALSE, fill = TRUE))
cty <- st_as_sf(maps::map("county", plot = FALSE, fill = TRUE))
cf <- as.data.table(maps::county.fips)
cty$geoid <- sprintf("%05d", cf$fips[match(cty$ID, cf$polyname)])
rps22 <- unique(border[year == 2022, .(geoid, rps_adoption)])
rps22 <- rps22[, .(rps = max(rps_adoption, na.rm = TRUE)), by = geoid]
cty <- merge(cty, rps22, by = "geoid")
cty$rps <- factor(cty$rps, c(1, 0), c("RPS in force, 2022", "No RPS, 2022"))
n_pairs <- uniqueN(border$pair_id)
n_cty <- uniqueN(border$geoid)

g2 <- ggplot() +
  geom_sf(data = states_sf, fill = "grey95", colour = NA) +
  geom_sf(data = cty, aes(fill = rps), colour = "white", linewidth = 0.05) +
  geom_sf(data = states_sf, fill = NA, colour = "grey30", linewidth = 0.25) +
  scale_fill_manual(values = c("RPS in force, 2022" = "#08519c",
                               "No RPS, 2022" = "#e6550d")) +
  coord_sf(crs = st_crs(5070), datum = NA) +
  labs(title = "Counties on a state border, by their state's RPS status",
       subtitle = sprintf(
         "build_border_panel(): %s cross-state pairs, %s counties",
         format(n_pairs, big.mark = ","), format(n_cty, big.mark = ",")),
       caption = "Lower 48 states. RPS measures from the rpspanel package.") +
  theme_void(base_size = 11) +
  theme(plot.title = element_text(face = "bold", colour = ink),
        plot.subtitle = element_text(colour = "grey35"),
        plot.caption = element_text(hjust = 0, colour = "grey40", size = 8),
        legend.position = "top", legend.justification = "left",
        legend.title = element_blank(),
        legend.margin = margin(6, 0, 0, 0),
        plot.margin = margin(5, 5, 5, 5))
ggsave("man/figures/README-border-map.png", g2, width = 7.5, height = 5,
       dpi = 150, bg = "white")

# ---- 3. One border pair -------------------------------------------------------
# The pair with the largest manufacturing employment where one side adopts
# an RPS and the other never does.
m <- border[industry == "manufacturing"]
cand <- m[, .(own = max(rps_adoption), nbr = max(nbr_rps_adoption),
              emp = mean(emp, na.rm = TRUE)), by = .(pair_id, side)]
cand <- cand[, .(ok = any(own == 1) && any(own == 0), emp = min(emp)),
             by = pair_id][ok == TRUE][order(-emp)]
pid <- cand$pair_id[1]
ex <- m[pair_id == pid]
names_tab <- as.data.table(maps::county.fips)[, .(
  geoid = sprintf("%05d", fips), polyname)]
ex <- merge(ex, names_tab, by = "geoid", all.x = TRUE)
ex[, label := paste0(tools::toTitleCase(sub("^[^,]*,", "", polyname)),
                     " County, ", state)]
adopt <- ex[rps_adoption == 1, min(year)]
g3 <- ggplot(ex, aes(year, emp / 1e3, colour = label)) +
  geom_vline(xintercept = adopt - 0.5, linetype = "dashed", colour = "grey50") +
  geom_line(linewidth = 0.9) +
  annotate("text", x = adopt - 0.3, y = Inf, vjust = 1.5, hjust = 0,
           label = sprintf("RPS adopted (%d)", adopt), size = 3.2,
           colour = "grey35") +
  scale_colour_manual(values = setNames(
    c("#08519c", "#e6550d"),
    c(ex[rps_adoption == 1, label[1]], ex[label != ex[rps_adoption == 1,
                                                       label[1]], label[1]]))) +
  scale_x_continuous(breaks = seq(1990, 2020, 5)) +
  scale_y_log10(labels = function(x) paste0(x, "k"),
                breaks = c(10, 20, 50, 100, 200, 400)) +
  labs(title = "One cross-border pair: manufacturing employment (log scale)",
       subtitle = sprintf("pair_id \"%s\", border %s", pid, ex$border[1]),
       x = NULL, y = NULL) +
  theme_readme
ggsave("man/figures/README-pair.png", g3, width = 7.5, height = 3.6,
       dpi = 150, bg = "white")
cat("Saved: national, border map, pair", pid, "\n")
