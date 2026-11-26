###############################################################################
# Preliminary figures for the thesis progress presentation (2 Dec 2026)
# Zoja Manček Páli – dike erosion resistance (spring vs winter)
#
# Data used (all in Data/):
#   - WP1WP2_2ndhalfApril_VaneTest.xlsx            spring vane test (Apr 2026)
#   - WP1_Winter_VaneTest.xlsx                      winter vane test (Nov 2026)
#   - WP1WP2_2ndhalfApril_VegetationCover.xlsx      spring pin-point cover
#   - WP1_Winter_VegetationCover.xlsx               winter pin-point cover
#   - WP1WP2_2ndhalfApril_RootMatQualityCategories.xlsx  RMQC root counts (spring)
#   - WP1WP2_2ndhalfApril_SoilProp.xlsx             moisture, OM, pH, Olsen P, NO3, NH4 (spring)
#   - WP1_Management.xlsx                           management history per plot (v2 classes)
#   - veldwerkWP1WP2_219plots.csv                   INBO plot info (Vegtype)
#   - WP1WP2_SampledLocations/  (shapefile)         plot coordinates
#
# Not used yet: RLD/RD/SRL (no root lengths entered yet). Add once the lab data are in.
###############################################################################

# ---- 0. Set-up --------------------------------------------------------------
setwd("~/")
setwd("Desktop/KU Leuven/Thesis")
getwd()
dir.create("Plots/prelim", showWarnings = FALSE, recursive = TRUE)

library(readxl)
library(dplyr)
library(tidyr)
library(ggplot2)
library(patchwork)
library(sf)
library(rnaturalearth)
library(rnaturalearthdata)
library(ggspatial)
library(maps)


# Optional packages (the script still runs without them)
has_ne   <- requireNamespace("rnaturalearth", quietly = TRUE) &&
            requireNamespace("rnaturalearthdata", quietly = TRUE)
has_ggsp <- requireNamespace("ggspatial", quietly = TRUE)
# install.packages(c("rnaturalearth", "rnaturalearthdata", "ggspatial"))

# One look for all figures
theme_set(theme_classic(base_size = 14) +
            theme(legend.position = "bottom",
                  strip.background = element_blank(),
                  strip.text = element_text(face = "bold")))
season_cols <- c("Spring" = "#2F6690", "Winter" = "#9A5B14")
group_cols  <- c("Grazed then mown" = "#1F3A2E", "Grazed" = "#C9A227",
                 "Mown since 2021" = "#8FA9BF")

save_fig <- function(p, name, w = 10, h = 5.6) {
  ggsave(file.path("Plots/prelim", paste0(name, ".png")), p,
         width = w, height = h, dpi = 300)
}

# ---- 1. Plot subsets from the management classification -------------------
# WP1_Management.xlsx, column ManagementHistory_simplified_v2:
#   "mowing since 2025"          -> grazed_mowed (19 plots, thesis focus)
#   "long-term grazing"          -> grazed       (19 plots, fallback comparison)
#   "mowing since at least 2021" -> mown_2021    (17 plots, not used for now)
#   NA (alternating grazing/mowing: BV09/031, TT09/031) -> excluded
management <- read_excel("Data/WP1_Management.xlsx") %>%
  select(PlotID, ManagementHistory, Mgmt = ManagementHistory_simplified_v2) %>%
  mutate(Mgmt = na_if(Mgmt, "NA"))

grazed_mowed <- management %>% filter(Mgmt == "mowing since 2025") %>% pull(PlotID)
grazed       <- management %>% filter(Mgmt == "long-term grazing") %>% pull(PlotID)
mown_2021    <- management %>% filter(Mgmt == "mowing since at least 2021") %>% pull(PlotID)
cat("grazed_mowed:", length(grazed_mowed), "| grazed:", length(grazed),
    "| mown_2021:", length(mown_2021), "\n")

inbo <- read.csv("Data/veldwerkWP1WP2_219plots.csv") %>%
  distinct(plotID, .keep_all = TRUE) %>%
  transmute(PlotID = plotID, Vegtype = factor(paste("Type", Vegtype)))

plot_info <- management %>%
  left_join(inbo, by = "PlotID") %>%
  mutate(Group = case_when(PlotID %in% grazed_mowed ~ "Grazed then mown",
                           PlotID %in% grazed       ~ "Grazed",
                           PlotID %in% mown_2021    ~ "Mown since 2021",
                           TRUE                     ~ "Other"),
         Group = factor(Group, levels = c("Grazed then mown", "Grazed",
                                          "Mown since 2021", "Other")))

# ---- 2. Vane test (spring + winter) -----------------------------------------
read_vane <- function(file, season) {
  read_excel(file) %>%
    transmute(PlotID, Sample, Shear = `Shear strength (kPa)`, Season = season)
}
vane <- bind_rows(
  read_vane("Data/WP1WP2_2ndhalfApril_VaneTest.xlsx", "Spring"),
  read_vane("Data/WP1_Winter_VaneTest.xlsx", "Winter")) %>%
  mutate(Season = factor(Season, levels = c("Spring", "Winter")))

vane_plot <- vane %>%
  group_by(PlotID, Season) %>%
  summarise(Shear_mean = mean(Shear, na.rm = TRUE),
            Shear_sd   = sd(Shear, na.rm = TRUE),
            n_points   = sum(!is.na(Shear)), .groups = "drop") %>%
  left_join(plot_info, by = "PlotID")

# ---- 3. Vegetation cover (spring + winter) ----------------------------------
# Recomputed from the raw pin hits, because the spring file stores V% as a
# fraction (0.89) and the winter file as a percentage (91.36).
read_cover <- function(file, season) {
  read_excel(file, sheet = 1) %>%
    transmute(PlotID, Sample,
              V = `V (vascular plant)`, M = `M (moss)`,
              S = `S (litter)`, K = `K (bare soil)`, Season = season)
}
cover_plot <- bind_rows(
  read_cover("Data/WP1WP2_2ndhalfApril_VegetationCover.xlsx", "Spring"),
  read_cover("Data/WP1_Winter_VegetationCover.xlsx", "Winter")) %>%
  mutate(tot = V + M + S + K,
         Vasc_pct = 100 * V / tot,
         Bare_pct = 100 * K / tot) %>%
  group_by(PlotID, Season) %>%
  summarise(Vasc_pct = mean(Vasc_pct, na.rm = TRUE),
            Bare_pct = mean(Bare_pct, na.rm = TRUE), .groups = "drop") %>%
  mutate(Season = factor(Season, levels = c("Spring", "Winter")))

(plot_data <- vane_plot %>% left_join(cover_plot, by = c("PlotID", "Season")))

# ---- 4. Root mat quality counts (spring) ------------------------------------
rmqc <- read_excel("Data/WP1WP2_2ndhalfApril_RootMatQualityCategories.xlsx",
                   sheet = "Data per sample") %>%
  transmute(PlotID, Sample, Depth = `Depth (cm)`,
            Roots = as.numeric(`Number of roots`)) %>%
  filter(!is.na(Roots)) %>%
  mutate(Depth_top = as.numeric(sub(" -.*", "", Depth)),
         Depth_mid = Depth_top + 1.25) %>%
  left_join(plot_info, by = "PlotID")

rmqc_plot_total <- rmqc %>%
  group_by(PlotID, Sample) %>%
  filter(n() == 8) %>%                       # only complete 0-20 cm cores
  summarise(Roots_0_20 = sum(Roots), .groups = "drop") %>%
  group_by(PlotID) %>%
  summarise(Roots_0_20 = mean(Roots_0_20), n_cores = n(), .groups = "drop")

# ---- 5. Soil properties (spring) --------------------------------------------
soil <- read_excel("Data/WP1WP2_2ndhalfApril_SoilProp.xlsx", sheet = 1) %>%
  filter(!is.na(PlotID)) %>%
  transmute(PlotID,
            Moisture_pct = 100 * Moisture,
            OM_pct = OM_percent_by_weight,
            pH = `Ph H2O`,
            P_mgkg = `mg P/kg soil`,          # Olsen P
            NO3_mgkg = `mg NO3/kg soil`,
            NH4_mgkg = `mg NH4-N/kg soil`) %>%
  mutate(NO3_mgkg = pmax(NO3_mgkg, 0))   # one slightly negative value -> 0
# NB: NH4-N is 0 in 57 of 58 plots (below detection?) - check with Merel
# before using it.

# ---- 6. Quick overview in the console ---------------------------------------
cat("\nPlots per group with vane data in BOTH seasons:\n")
plot_data %>% count(PlotID, Group) %>% filter(n == 2) %>%
  count(Group, name = "n_plots") %>% print()
cat("\nVegetation types within grazed_mowed:\n")
print(table(plot_info$Vegtype[plot_info$PlotID %in% grazed_mowed]))
cat("\nPlots with RMQC counts:", n_distinct(rmqc$PlotID),
    "(of which grazed_mowed:", sum(unique(rmqc$PlotID) %in% grazed_mowed), ")\n")

###############################################################################
# FIGURES
###############################################################################

# ---- Fig 1. Map: selected plots + Belgium locator ---------------------------
locs <- st_read("Data/WP1WP2_SampledLocations/WP1WP2_SampledLocations.shp",
                quiet = TRUE) %>%
  distinct(plotID, .keep_all = TRUE) %>%           # 2 corner points per plot
  rename(PlotID = plotID) %>%
  left_join(plot_info %>% select(PlotID, Group), by = "PlotID") %>%
  filter(Group %in% c("Grazed then mown", "Grazed")) %>%
  st_transform(4326)

study_bbox <- st_as_sfc(st_bbox(st_buffer(st_transform(locs, 31370), 3000))) %>%
  st_transform(4326)

# Main map
map_main <- ggplot()
if (has_ggsp) {
  map_main <- map_main +
    ggspatial::annotation_map_tile(type = "cartolight", zoom = 12, progress = "none")
}
map_main <- map_main +
  geom_sf(data = locs, aes(fill = Group, shape = Group), size = 3,
          colour = "white", stroke = 0.6) +
  scale_fill_manual(values = group_cols, name = NULL) +
  scale_shape_manual(values = c("Grazed then mown" = 21, "Grazed" = 24), name = NULL) +
  coord_sf(crs = 4326) +
  labs(x = NULL, y = NULL)
if (has_ggsp) {
  map_main <- map_main +
    ggspatial::annotation_north_arrow(location = "tl", which_north = "true",
                                      height = unit(1, "cm"), width = unit(1, "cm")) +
    ggspatial::annotation_scale(location = "br", width_hint = 0.2)
}

# Belgium locator (study area as a red square)
if (has_ne) {
  belgium <- rnaturalearth::ne_countries(country = "Belgium", scale = "medium",
                                         returnclass = "sf")
} else {
  # fallback without rnaturalearth (coarser outline)
  belgium <- st_as_sf(maps::map("world", "Belgium", plot = FALSE, fill = TRUE))
}
(map_belgium <- ggplot() +
  geom_sf(data = belgium, fill = "palegreen3", colour = "lightgreen", linewidth = 0.3, alpha = 0.3) +
  geom_sf(data = study_bbox, fill = NA, colour = "orchid3", linewidth = 1) +
  theme_void() +
  theme(panel.background = element_rect(fill = "white", colour = "#5B6A62")))

# Separate files (so you can place the locator yourself) ...
ggsave("map_belgium.png", map_belgium, w = 9, h = 7)
ggsave("map_belgium_main.png", map_main, w = 9, h = 7)

save_fig(map_belgium, "fig1b_map_belgium_locator", w = 4, h = 3.4)
# ... and a combined version with the locator as an inset (bottom right,
# where there are no plots)
map_combined <- map_main +
  inset_element(map_belgium, left = 0.68, bottom = 0.02, right = 1, top = 0.32,
                align_to = "panel")
save_fig(map_combined, "fig1_map_with_inset", w = 9, h = 7)

# ---- Fig 2. RQ1: shear strength spring vs winter, per plot ------------------
fig2 <- plot_data %>%
  filter(Group %in% c("Grazed then mown", "Grazed")) %>%
  ggplot(aes(Season, Shear_mean)) +
  geom_line(aes(group = PlotID, colour = Vegtype), alpha = 0.7) +
  geom_point(aes(colour = Vegtype), size = 2) +
  stat_summary(fun.data = mean_se, geom = "pointrange", colour = "black",
               size = 0.8, position = position_nudge(x = c(-0.12, 0.12))) +
  facet_wrap(~ Group) +
  scale_colour_brewer(palette = "Dark2", name = "Vegetation type") +
  labs(x = NULL, y = "Vane shear strength (kPa)\n(plot mean of 9 points)",
       caption = "Black: mean and SE across plots")
save_fig(fig2, "fig2_shear_spring_winter")

# ---- Fig 3. RQ1: shear strength by vegetation type and season ---------------
fig3 <- plot_data %>%
  filter(Group == "Grazed then mown") %>%
  ggplot(aes(Vegtype, Shear_mean, fill = Season)) +
  geom_boxplot(outlier.shape = NA, alpha = 0.6, width = 0.6,
               position = position_dodge(0.7)) +
  geom_point(aes(colour = Season), size = 2,
             position = position_jitterdodge(jitter.width = 0.1, dodge.width = 0.7)) +
  scale_fill_manual(values = season_cols) +
  scale_colour_manual(values = season_cols) +
  labs(x = "Vegetation type (Vandevoorde et al., 2019)",
       y = "Vane shear strength (kPa)", fill = NULL, colour = NULL,
       title = "Grazed then mown plots")
save_fig(fig3, "fig3_shear_by_vegtype")

# ---- Fig 4. Vegetation cover and its link with shear strength ---------------
fig4a <- plot_data %>%
  filter(Group %in% c("Grazed then mown", "Grazed")) %>%
  ggplot(aes(Season, Vasc_pct)) +
  geom_line(aes(group = PlotID), colour = "grey70") +
  geom_point(aes(colour = Season), size = 2) +
  stat_summary(fun.data = mean_se, geom = "pointrange", size = 0.8) +
  facet_wrap(~ Group) +
  scale_colour_manual(values = season_cols, guide = "none") +
  labs(x = NULL, y = "Vascular plant cover (%)")
fig4b <- plot_data %>%
  filter(Group %in% c("Grazed then mown", "Grazed")) %>%
  ggplot(aes(Vasc_pct, Shear_mean, colour = Season)) +
  geom_point(size = 2) +
  geom_smooth(method = "lm", se = FALSE) +
  scale_colour_manual(values = season_cols, name = NULL) +
  labs(x = "Vascular plant cover (%)", y = "Vane shear strength (kPa)")
fig4 <- fig4a + fig4b + plot_layout(widths = c(1.3, 1)) +
  plot_annotation(tag_levels = "a")
save_fig(fig4, "fig4_cover")

# ---- Fig 5. RQ2: root counts with depth (RMQC, spring) ----------------------
rmqc_depth <- rmqc %>%
  filter(Group %in% c("Grazed then mown", "Grazed")) %>%
  group_by(PlotID, Group, Depth_mid) %>%
  summarise(Roots = mean(Roots), .groups = "drop")
n_lab <- rmqc_depth %>% distinct(PlotID, Group) %>% count(Group) %>%
  mutate(lab = paste0(Group, " (n = ", n, " plots)"))
fig5 <- rmqc_depth %>%
  left_join(n_lab, by = "Group") %>%
  mutate(lab = factor(lab, levels = n_lab$lab[order(n_lab$Group)])) %>%
  ggplot(aes(Depth_mid, Roots)) +
  geom_line(aes(group = PlotID), colour = "grey75") +
  stat_summary(aes(colour = Group), fun = mean, geom = "line", linewidth = 1.2) +
  stat_summary(aes(colour = Group), fun.data = mean_se, geom = "pointrange") +
  scale_x_reverse(breaks = seq(0, 20, 5)) +
  coord_flip() +
  facet_wrap(~ lab) +
  scale_colour_manual(values = group_cols, guide = "none") +
  labs(x = "Depth (cm)", y = "Roots per 2.5 cm slice (mean of cores)",
       caption = "Spring 2026; grey = individual plots")
save_fig(fig5, "fig5_rmqc_depth")

# ---- Fig 6. RQ3 preview: shear strength vs roots and moisture (spring) ------
spring <- plot_data %>%
  filter(Season == "Spring") %>%
  left_join(rmqc_plot_total, by = "PlotID") %>%
  left_join(soil, by = "PlotID")

fig6a <- spring %>%
  filter(!is.na(Roots_0_20)) %>%
  ggplot(aes(Roots_0_20, Shear_mean)) +
  geom_smooth(method = "lm", colour = "#1F3A2E", fill = "grey85") +
  geom_point(aes(colour = Group), size = 2.5) +
  scale_colour_manual(values = c(group_cols, "Other" = "grey60"), name = NULL, drop = TRUE) +
  labs(x = "Roots counted, 0-20 cm (per core)", y = "Vane shear strength (kPa)")
fig6b <- spring %>%
  filter(!is.na(Moisture_pct)) %>%
  ggplot(aes(Moisture_pct, Shear_mean)) +
  geom_smooth(method = "lm", colour = "#1F3A2E", fill = "grey85") +
  geom_point(aes(colour = Group), size = 2.5) +
  scale_colour_manual(values = c(group_cols, "Other" = "grey60"), name = NULL) +
  labs(x = "Soil moisture (% gravimetric)", y = "Vane shear strength (kPa)")
fig6 <- fig6a + fig6b + plot_layout(guides = "collect") +
  plot_annotation(tag_levels = "a", caption = "Spring 2026, all plots with data") &
  theme(legend.position = "bottom")
save_fig(fig6, "fig6_shear_roots_moisture")

# ---- Fig 7. RQ4 preview: soil fertility per group, and roots vs P ----------
fert <- soil %>%
  left_join(plot_info %>% select(PlotID, Group), by = "PlotID") %>%
  filter(Group %in% c("Grazed then mown", "Grazed", "Mown since 2021"))
fig7a <- fert %>%
  pivot_longer(c(P_mgkg, NO3_mgkg, OM_pct), names_to = "var", values_to = "value") %>%
  mutate(var = recode(var, P_mgkg = "Olsen P (mg/kg)",
                      NO3_mgkg = "NO3 (mg/kg)", OM_pct = "Organic matter (%)")) %>%
  ggplot(aes(Group, value, fill = Group)) +
  geom_boxplot(outlier.shape = NA, alpha = 0.6) +
  geom_jitter(width = 0.15, size = 1.5, alpha = 0.7) +
  facet_wrap(~ var, scales = "free_y") +
  scale_fill_manual(values = group_cols, guide = "none") +
  scale_x_discrete(labels = function(x) sub(" ", "\n", x)) +
  labs(x = NULL, y = NULL)
fig7b <- spring %>%
  filter(!is.na(Roots_0_20), !is.na(P_mgkg)) %>%
  ggplot(aes(P_mgkg, Roots_0_20)) +
  geom_smooth(method = "lm", colour = "#1F3A2E", fill = "grey85") +
  geom_point(aes(colour = Group), size = 2.5) +
  scale_colour_manual(values = c(group_cols, "Other" = "grey60"), name = NULL) +
  labs(x = "Olsen P (mg/kg soil)", y = "Roots counted, 0-20 cm (per core)")
fig7 <- fig7a / fig7b + plot_layout(heights = c(1, 1)) +
  plot_annotation(tag_levels = "a", caption = "Spring 2026")
save_fig(fig7, "fig7_fertility", w = 10, h = 9)

###############################################################################
# PRELIMINARY NUMBERS + ROUGH POWER CHECK (not final statistics!)
###############################################################################
paired <- plot_data %>%
  select(PlotID, Group, Season, Shear_mean) %>%
  pivot_wider(names_from = Season, values_from = Shear_mean) %>%
  filter(!is.na(Spring), !is.na(Winter)) %>%
  mutate(diff = Winter - Spring)

cat("\n--- Spring vs winter shear strength (plot means) ---\n")
paired %>%
  filter(Group %in% c("Grazed then mown", "Grazed")) %>%
  group_by(Group) %>%
  summarise(n = n(), spring = mean(Spring), winter = mean(Winter),
            mean_diff = mean(diff), sd_diff = sd(diff),
            p_paired_t = t.test(Winter, Spring, paired = TRUE)$p.value) %>%
  print()

# How many plots would a paired t-test need (80 % power, alpha = 0.05) to
# detect the spring-winter difference observed in grazed_mowed?
gm <- paired %>% filter(Group == "Grazed then mown")
pw <- power.t.test(delta = abs(mean(gm$diff)), sd = sd(gm$diff),
                   sig.level = 0.05, power = 0.80, type = "paired")
cat("\nPlots needed (paired, 80% power) for the observed season effect:",
    ceiling(pw$n), "\n")
# Power you currently have with the grazed_mowed plots
pw_now <- power.t.test(n = nrow(gm), delta = abs(mean(gm$diff)), sd = sd(gm$diff),
                       sig.level = 0.05, type = "paired")
cat("Current power with", nrow(gm), "plots:", round(pw_now$power, 2), "\n")
# NB: this is only the simplest case (season main effect). The season ×
# vegetation interaction needs a simulation-based power analysis on the
# mixed model (e.g. package 'simr') – that is the planned next step.
