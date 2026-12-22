# fig_map.R - Figure 1: where the main estimation sample competes. Drawn from output_stata/map_meets.csv
# (stata/18_mapdata.do), the 2023 Census Gazetteer of places and the 2024 Census cartographic boundary file of
# states (data/raw/geo/), and Natural Earth country outlines (rnaturalearth).
# (a) US meets of the sample at the internal point of their Census place, marker area proportional to the
#     lifter-meets of the sample, coloured by the regimes in which the sample's lifters competed at the meet.
# (b) First untested meets of switchers of the main sample from tested to untested competition, by US state.
# (c) Lifter-meets of the sample by country.
# Usage: Rscript R/fig_map.R  (PLD_ROOT set to the project folder). Saves output_stata/figures/fig1_map.(pdf|png)
# and writes output_stata/map_geocode_log.csv with the matching rates quoted in the caption.

suppressPackageStartupMessages({
  library(ggplot2); library(dplyr); library(readr); library(tidyr); library(patchwork); library(scales); library(sf)
})
sf_use_s2(FALSE)

ROOT <- Sys.getenv("PLD_ROOT", unset = getwd())
OUT <- file.path(ROOT, "output_stata")
FIG <- file.path(OUT, "figures")
GEO <- file.path(ROOT, "data", "raw", "geo")
dir.create(FIG, showWarnings = FALSE, recursive = TRUE)

FONT <- "Source Sans 3"
# palette shared with R/figures.R: navy for tested, crimson for untested, teal for both;
# counts of switches take a perceptually uniform sequential map (mako), lifter-meets by country a crimson ramp
NAVY <- "#1B3A5C"; CRIMSON <- "#B0263A"; TEAL <- "#2A8C82"; GREY <- "#8C939D"; INK <- "#1F1F1F"
ALBERS <- 5070   # NAD83 / Conus Albers

theme_map <- function(base = 8) {
  theme_void(base_size = base, base_family = FONT) +
    theme(
      text = element_text(colour = INK),
      plot.title = element_text(size = base, face = "plain", hjust = 0, margin = margin(b = 3)),
      plot.tag = element_text(size = base + 1, face = "bold", colour = INK), plot.tag.position = "topleft",
      plot.title.position = "plot",
      legend.position = "bottom", legend.title = element_text(size = base - 0.5, colour = INK),
      legend.text = element_text(size = base - 1, colour = INK),
      legend.key.size = unit(8, "pt"), legend.margin = margin(t = 0), legend.box.spacing = unit(2, "pt"),
      plot.margin = margin(3, 4, 3, 4)
    )
}

# ---------------------------------------------------------------- meets
meets <- read_csv(file.path(OUT, "map_meets.csv"), show_col_types = FALSE,
                  col_types = cols(MeetState = col_character(), MeetTown = col_character(), .default = col_guess()))
meets <- meets %>%
  mutate(regime = case_when(n_tested > 0 & n_untested > 0 ~ "Both",
                            n_untested > 0 ~ "Untested only",
                            TRUE ~ "Tested only"))

# ---------------------------------------------------------------- geocoding of US meets (place internal points)
norm_place <- function(s) {
  s <- tolower(trimws(s))
  s <- gsub("\\(.*?\\)", " ", s)
  s <- gsub("\\bst\\.?\\s", "saint ", s)
  s <- gsub("\\bft\\.?\\s", "fort ", s)
  s <- gsub("\\bmt\\.?\\s", "mount ", s)
  s <- gsub("[^a-z0-9 ]", " ", s)
  trimws(gsub("\\s+", " ", s))
}
suffix <- paste0("\\s+(city and borough|consolidated government.*|metropolitan government.*|unified government.*|",
                 "city|town|village|borough|CDP|municipality|plantation|township|comunidad|zona urbana|",
                 "urban county)$")
gz_file <- unzip(file.path(GEO, "2023_Gaz_place_national.zip"), exdir = tempdir())
gz <- read_tsv(gz_file[grepl("\\.txt$", gz_file)][1], show_col_types = FALSE, col_types = cols(.default = "c"))
names(gz) <- trimws(names(gz))
gz <- gz %>%
  mutate(base = gsub("\\s*\\(balance\\)", "", NAME),
         base = sub(suffix, "", base, ignore.case = TRUE),
         key = norm_place(base), aland = as.numeric(ALAND),
         lat = as.numeric(INTPTLAT), lon = as.numeric(INTPTLONG)) %>%
  group_by(USPS, key) %>% slice_max(aland, n = 1, with_ties = FALSE) %>% ungroup() %>%
  select(USPS, key, lat, lon)

us <- meets %>% filter(MeetCountry == "USA") %>%
  mutate(key = norm_place(MeetTown)) %>%
  left_join(gz, by = c("MeetState" = "USPS", "key" = "key"))

geolog <- tibble(
  item = c("meets_sample", "lifter_meets_sample", "meets_usa", "lifter_meets_usa", "meets_usa_with_state",
           "meets_usa_geocoded", "lifter_meets_usa_geocoded", "meets_usa_geocoded_contiguous",
           "first_untested_usa", "first_untested_usa_with_state"),
  value = c(nrow(meets), sum(meets$n_lm), nrow(us), sum(us$n_lm), sum(!is.na(us$MeetState)),
            sum(!is.na(us$lat)), sum(us$n_lm[!is.na(us$lat)]),
            sum(!is.na(us$lat) & !(us$MeetState %in% c("AK", "HI", "PR", "GU", "VI"))),
            sum(us$n_switch), sum(us$n_switch[!is.na(us$MeetState)])))
write_csv(geolog, file.path(OUT, "map_geocode_log.csv"))
print(geolog, n = 20)

# ---------------------------------------------------------------- boundaries
st_file <- unzip(file.path(GEO, "cb_2024_us_state_500k.zip"), exdir = tempdir())
states <- st_read(st_file[grepl("\\.shp$", st_file)][1], quiet = TRUE) %>%
  filter(!STUSPS %in% c("AK", "HI", "PR", "VI", "GU", "AS", "MP")) %>%
  st_transform(ALBERS)
# one marker per place: meets held in the same town are pooled, and the colour says whether the sample's lifters
# competed only in tested divisions there, only in untested divisions, or in both (at the same or different meets)
pts <- us %>% filter(!is.na(lat), !MeetState %in% c("AK", "HI", "PR", "GU", "VI")) %>%
  group_by(MeetState, key, lat, lon) %>%
  summarise(n_meets = n(), n_lm = sum(n_lm), n_tested = sum(n_tested), n_untested = sum(n_untested),
            .groups = "drop") %>%
  mutate(regime = case_when(n_tested > 0 & n_untested > 0 ~ "Both",
                            n_untested > 0 ~ "Untested only", TRUE ~ "Tested only"),
         regime = factor(regime, levels = c("Tested only", "Untested only", "Both"))) %>%
  st_as_sf(coords = c("lon", "lat"), crs = 4269) %>% st_transform(ALBERS) %>%
  arrange(desc(n_lm))   # small markers drawn last, on top

# places quoted in the text: places in the contiguous states, places with both regimes and their share
# of the sample's lifter-meets in those places; switches by state
pl <- pts %>% st_drop_geometry()
sw_state <- us %>% filter(!is.na(MeetState)) %>% group_by(MeetState) %>% summarise(sw = sum(n_switch), .groups = "drop") %>%
  arrange(desc(sw))
places <- tibble(
  item = c("places_contiguous", "places_both", "lm_places_contiguous", "lm_places_both",
           paste0("state", 1:3, "_", sw_state$MeetState[1:3])),
  value = c(nrow(pl), sum(pl$regime == "Both"), sum(pl$n_lm), sum(pl$n_lm[pl$regime == "Both"]), sw_state$sw[1:3]))
write_csv(places, file.path(OUT, "map_places.csv"))
print(places)

n_by <- pts %>% st_drop_geometry() %>% group_by(regime) %>% summarise(n = n(), meets = sum(n_meets), lm = sum(n_lm))
lab_regime <- setNames(sprintf("%s (%s places)", n_by$regime, comma(n_by$n)), n_by$regime)

pa <- ggplot() +
  geom_sf(data = states, fill = "#F4F5F7", colour = "#B4B9C0", linewidth = 0.18) +
  geom_sf(data = pts, aes(size = n_lm, fill = regime), shape = 21, colour = "white", stroke = 0.15, alpha = 0.8) +
  scale_fill_manual(values = c("Tested only" = NAVY, "Untested only" = CRIMSON, "Both" = TEAL),
                    labels = lab_regime, name = NULL,
                    guide = guide_legend(order = 1, override.aes = list(size = 2.6, alpha = 0.95))) +
  scale_size_area(max_size = 8, breaks = c(10, 100, 500, 1500), labels = comma, name = "Lifter-meets of the sample",
                  guide = guide_legend(order = 2, override.aes = list(fill = GREY, alpha = 0.8))) +
  coord_sf(crs = ALBERS, expand = FALSE, datum = NA) +
  labs(title = "Places of US meets of the main sample, 2010–2026, by regime") +
  theme_map() + theme(legend.box = "horizontal", legend.spacing.x = unit(4, "pt"))

# ---------------------------------------------------------------- switches by state
sw <- us %>% filter(!is.na(MeetState)) %>% group_by(MeetState) %>%
  summarise(switches = sum(n_switch), .groups = "drop")
st_sw <- states %>% left_join(sw, by = c("STUSPS" = "MeetState")) %>%
  mutate(switches = replace_na(switches, 0L),
         bin = cut(switches, breaks = c(-Inf, 0, 10, 25, 50, 100, 200, Inf),
                   labels = c("0", "1–10", "11–25", "26–50", "51–100", "101–200", ">200")))
pal <- setNames(c("#F4F5F7", viridisLite::mako(6, begin = 0.25, end = 0.92, direction = -1)),
                c("0", "1–10", "11–25", "26–50", "51–100", "101–200", ">200"))
pb <- ggplot(st_sw) +
  geom_sf(aes(fill = bin), colour = "white", linewidth = 0.2) +
  scale_fill_manual(values = pal, drop = FALSE, name = "First untested meets of switchers",
                    guide = guide_legend(nrow = 1, title.position = "top", label.position = "bottom",
                                         keywidth = unit(13, "pt"), keyheight = unit(6, "pt"))) +
  coord_sf(crs = ALBERS, expand = FALSE, datum = NA) +
  labs(title = "Switches to untested competition, by state") +
  theme_map()

# ---------------------------------------------------------------- lifter-meets by country
ctry_map <- c("USA" = "United States of America", "England" = "United Kingdom", "Scotland" = "United Kingdom",
              "Wales" = "United Kingdom", "N.Ireland" = "United Kingdom", "UK" = "United Kingdom",
              "Russia" = "Russia", "Czechia" = "Czechia", "Serbia" = "Republic of Serbia")
bycty <- meets %>% mutate(admin = ifelse(MeetCountry %in% names(ctry_map), ctry_map[MeetCountry], MeetCountry)) %>%
  group_by(admin) %>% summarise(lm = sum(n_lm), .groups = "drop")
world <- rnaturalearth::ne_countries(scale = 50, returnclass = "sf") %>%
  filter(admin != "Antarctica") %>% select(admin)
miss <- setdiff(bycty$admin, world$admin)
if (length(miss)) message("countries not matched: ", paste(miss, collapse = ", "))
wd <- world %>% left_join(bycty, by = "admin") %>%
  mutate(bin = cut(lm, breaks = c(0, 100, 1000, 5000, Inf),
                   labels = c("1–100", "101–1,000", "1,001–5,000", ">5,000")))
palw <- c("1–100" = "#F3D3D7", "101–1,000" = "#DE8E99", "1,001–5,000" = "#B8394F", ">5,000" = "#6E1222")
pc <- ggplot(wd) +
  geom_sf(aes(fill = bin), colour = "white", linewidth = 0.1) +
  scale_fill_manual(values = palw, breaks = names(palw), drop = FALSE, na.value = "#E6E8EB",
                    name = "Lifter-meets of the sample",
                    guide = guide_legend(nrow = 1, title.position = "top", label.position = "bottom",
                                         keywidth = unit(13, "pt"), keyheight = unit(6, "pt"))) +
  coord_sf(crs = "+proj=eqearth", expand = FALSE, datum = NA) +
  labs(title = "Lifter-meets of the sample, by country") +
  theme_map()

fig <- (pa / (pb + plot_spacer() + pc + plot_layout(widths = c(1, 0.06, 1.12))) + plot_layout(heights = c(1.45, 1)) +
  plot_annotation(tag_levels = "a")) &
  theme(plot.tag = element_text(family = FONT, size = 9, face = "bold", colour = INK))
ggsave(file.path(FIG, "fig1_map.pdf"), fig, width = 7.2, height = 7.4, units = "in", device = cairo_pdf)
ggsave(file.path(FIG, "fig1_map.png"), fig, width = 7.2, height = 7.4, units = "in", dpi = 600,
       device = ragg::agg_png, bg = "white")
message("saved fig1_map")

# numbers for the caption
bysw <- us %>% filter(!is.na(MeetState)) %>% group_by(MeetState) %>% summarise(s = sum(n_switch)) %>% arrange(desc(s))
print(head(bysw, 8))
print(bycty %>% arrange(desc(lm)) %>% head(10))
print(n_by)
cat("places:", nrow(pts), " max lifter-meets at a place:", max(pts$n_lm), "\n")
