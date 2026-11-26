#######################################################################
#             Freshwater Ecology – Abdij van Park 2026                #
#                             Group 1                                 #
#######################################################################

#WD
setwd("/Users/zojamancekpali/Desktop/KU Leuven/FWME") #on laptop: /Users/zojamancekpali/Desktop/KU Leuven/FWME;
#on big computer: ~/Desktop/KU Leuven/FWME
getwd()

#Libraries
library("vegan")
library("readxl")
library("dplyr")
library("tidyr")
library("ggplot2")
library("patchwork")
install.packages("ragg") #for subscripts etc
install.packages("remotes")
remotes::install_github("RS-eco/traitdata")
library("traitdata") #tools -> global options -> general -> graphics -> backend: AGG

#Data ----
file <- "Dataset Abdij van Park - 2026(1).xlsx" #on iMac: Dataset Abdij van Park - 2026.xlsx
abiotic <- read_excel(file, sheet = "Abiotic", range = "A1:S6")
zooplankton <- read_excel(file, sheet = "Zooplankton", range = "A1:H6")
macroiverts <- read_excel(file, sheet = "Macroinvertebrates", range = "A1:AA6")
macrophytes <- read_excel(file, sheet = "Macrophytes", range = "A1:F6")
fish <- read_excel(file, sheet = "Fish", range = "A1:L6")
trends_raw <- read_excel(file, sheet = "MMIF + trends", range = "A3:AQ7",
                         col_names = FALSE, .name_repair = "minimal")
head(abiotic)

#Colours etc.----
sites <- c("Abdij 1", "Abdij 2", "Abdij 3", "Abdij 4", "Molenbeek")
sites_short <- c("A1", "A2", "A3", "A4", "Mb")
site_colours <- c("Abdij 1" = "#2a78d6", "Abdij 2" = "#eb6834", 
                  "Abdij 3" = "#1baf7a", "Abdij 4" = "#eda100", 
                  "Molenbeek" = "#e87ba4")

theme_FWME <- theme_classic(base_size = 9) + 
              theme(pannel.grid.minor = element_blank(),
                    pannel.grid.major.x = element_blank(), 
                    plot.title = element_blank(),
                    strip.text = element_text(face = "bold", hjust = 0),
                    axis.line = element_line(colour = "grey60", linewidth = 0.3))

#Matrices ----
to_matrix <- function(d) {
  m <- d %>%
    select(-Nr, -Name) %>%
    mutate(across(everything(), ~ replace_na(suppressWarnings(as.numeric(.x)), 0))) %>% #empty = 0
    as.matrix()
  rownames(m) <- sites #site names as row names
  m}
(zoo_num <- to_matrix(zooplankton))
(mi_num <- to_matrix(macroiverts))
(fish_num <- to_matrix(fish))
(macro_num <- to_matrix(macrophytes))

  #Nauplii = copepod larvae -> merging with cyclopoids (as they are not separate taxa)
  zoo_taxa <- zoo_num
  zoo_taxa[, "Cyclopoid Copepoda"] <- zoo_taxa[, "Cyclopoid Copepoda"] + zoo_taxa[, "nauplius larva"]
  zoo_taxa <- zoo_taxa[, colnames(zoo_taxa) != "nauplius larva"]
  
#Abiotic (water quality etc) ----
environment <- data.frame(Site = sites,
                          max_depth = as.numeric(abiotic[[7]]),
                          EC = as.numeric(abiotic[[9]]),
                          pH = as.numeric(abiotic[[10]]),
                          O2 = as.numeric(abiotic[[11]]),
                          Chl = as.numeric(abiotic[[12]]),
                          PC = as.numeric(abiotic[[13]]),
                          TN = as.numeric(abiotic[[14]]),
                          TP = as.numeric(abiotic[[15]]),
                          Snell = as.numeric(abiotic[[16]]),
                          trees = as.numeric(abiotic[[17]]),
                          sludge = as.numeric(abiotic[[18]]))

environment %>% mutate(PC_Chl = round(PC/Chl, 1),
                         snell_pct = round(100*Snell/max_depth))

#Trends ----
years <- 2020:2026
get_trend <- function(cols, variable) {
  trends_raw[, cols] %>%
    setNames(years) %>% 
    mutate(across(everything(), ~ suppressWarnings(as.numeric(.x)))) %>%
    mutate(Site = sites) %>%
    pivot_longer(-Site, names_to = "Year", values_to = variable) %>%
    mutate(Year = as.integer(Year))}
  
trends <- get_trend(3:9, "MMIF") %>%
  left_join(get_trend(13:19, "Fish"), by = c("Site", "Year")) %>%
  left_join(get_trend(23:29, "TN"), by = c("Site", "Year")) %>%
  left_join(get_trend(30:36, "TP"), by = c("Site", "Year")) %>%
  left_join(get_trend(37:43, "Snell"), by = c("Site", "Year")) %>%
  mutate(Site = factor(Site, levels = sites))

trend_plot <- function(variable, ylab, log = FALSE) {
  p <- trends %>%
    ggplot(aes(x = Year, y = .data[[variable]], colour = Site, shape = Site, fill = Site)) +
    geom_line(linewidth = 0.7) + #breaks at missing years
    geom_point(size = 1.8, na.rm = TRUE) +
    scale_colour_manual(values = site_colours) +
    scale_fill_manual(values = site_colours) +
    scale_shape_manual(values = c(16, 15, 17, 18, 25)) +
    scale_x_continuous(breaks = c(2020, 2022, 2024, 2026)) +
    labs(x = NULL, y = ylab) +
    theme_FWME
  if (log) p <- p + scale_y_log10()
  p}

mmif_classes <- data.frame(ymin = c(0, 0.275, 0.475, 0.675),
                           ymax = c(0.275, 0.475, 0.675, 0.8),
                           fill = c("#f6d6d6", "#fbe3cc", "#fbf1c8", "#ddefd8"),
                           label = c("Bad", "Poor", "Moderate", "Good"))

p_mmif <- trend_plot("MMIF", "MMIF")
p_mmif$layers <- c(geom_rect(data = mmif_classes, aes(xmin = -Inf, xmax = Inf, ymin = ymin, ymax = ymax),
                             fill = mmif_classes$fill, inherit.aes = FALSE), p_mmif$layers) #bands behind lines
(p_mmif <- p_mmif +
    annotate("text", x = Inf, y = mmif_classes$ymax - 0.01,
             label = mmif_classes$label, hjust = 1.05, vjust = 1, size = 2, colour = "grey40") +
    coord_cartesian(ylim = c(0, 0.8)) +
    theme(plot.margin = margin(5, 22, 5, 5)) +
    labs(y = "MMIF") +
    theme(strip.text = element_blank(),
          strip.background = element_blank()))
ggsave("mmif_overtime.png", p_mmif, width = 6, height = 5)

p_tp <- trend_plot("TP", "Total P (mg/L)") +
  geom_hline(yintercept = 0.105, linetype = "dashed", colour = "grey30") +
  geom_hline(yintercept = 0.14, linetype = "dotted", colour = "grey30")

p_tn <- trend_plot("TN", "Total N (mg/L)") +
  geom_hline(yintercept = 1.3, linetype = "dashed", colour = "grey30") +
  geom_hline(yintercept = 4, linetype = "dotted", colour = "grey30")

p_snell <- trend_plot("Snell", "Snell's depth (cm)") +
  geom_hline(yintercept = 90, linetype = "dashed", colour = "grey30")

p_fish <- trend_plot("Fish", "Fish catch (n, log scale)", log = TRUE)

(p_trends <- (p_mmif | p_snell | p_tp | p_tn | p_fish) +
    plot_layout(guides = "collect") +
    plot_annotation(tag_levels = "a", tag_suffix = ")") &
    theme(legend.position = "bottom",
          legend.title = element_blank(),
          plot.tag = element_text(face = "bold", size = 10))) #"dashed = Flemish standard for lakes, dotted = for small brooks"
ggsave("trends.png", p_trends, width = 12, height = 4)

#Water quality ----
wq_labels <- c(TP = "Total P (mg/L)",
               TN = "Total N (mg/L)",
               Chl = "Chlorophyll a (\u00b5g/L)",
               PC = "Phycocyanin (\u00b5g/L)",
               O2 = "Dissolved O2 (mg/L)",
               EC = "Conductivity (\u00b5S/cm)",
               pH = "pH",
               Snell = "Snell's depth (cm)",
               sludge = "Sludge (cm)")

panel_tags <- data.frame(variable = factor(wq_labels, levels = wq_labels),
                         tag = paste0(letters[seq_along(wq_labels)], ")")) 

norms <- data.frame(var = rep(c("TP", "TN", "O2", "EC", "pH", "Snell"), each = 5),
                    short = rep(sites_short, 6),
                    norm = c(0.105, 0.105, 0.105, 0.105, 0.14, #TP
                             1.3, 1.3, 1.3, 1.3, 4, #TN
                             6, 6, 6, 6, 6, #dissolved O2 minimum
                             1000, 1000, 1000, 1000, 600, #conductivity maximum
                             8.5, 8.5, 8.5, 8.5, 8.5, #pH maximum
                             90, 90, 90, 90, NA)) %>% #transparency
  mutate(variable = factor(wq_labels[var], levels = wq_labels),
         short = factor(short, levels = sites_short))

wq_long <- environment %>%
  select(Site, all_of(names(wq_labels))) %>%
  pivot_longer(-Site, names_to = "variable", values_to = "value") %>%
  mutate(variable = factor(wq_labels[variable], levels = wq_labels),
         short = factor(sites_short[match(Site, sites)], levels = sites_short),
         label = case_when(is.na(value) ~ ">16*",
                           value < 1 ~ sprintf("%.2f", value),
                           value < 100 ~ sprintf("%.1f", value),
                           TRUE ~ sprintf("%.0f", value)))

wq_long <- wq_long %>%
  left_join(select(norms, variable, short, norm), by = c("variable", "short")) %>%
  mutate(label_y = case_when(!is.na(value) & !is.na(norm) &
                               norm > value & norm < value * 1.2 ~ norm, 
                             TRUE ~ replace_na(value, 0)))

oecd <- data.frame(variable = factor(wq_labels[c("Chl", "TP")], levels = wq_labels),
                   y = c(25, 0.1),
                   label = c("OECD hypertrophic (>25)", "OECD hypertrophic (>0.1)")) #OECD 1982

depth <- data.frame(variable = factor(unname(wq_labels["Snell"]), levels = wq_labels),
                    short = factor(sites_short, levels = sites_short),
                    y = environment$max_depth)

(p_wq <- ggplot(wq_long, aes(x = short, y = value, fill = Site)) +
    geom_col(width = 0.72, colour = "white", na.rm = TRUE) + 
    geom_errorbar(data = norms, aes(x = short, ymin = norm, ymax = norm), inherit.aes = FALSE,
                  width = 0.9, linetype = "dashed", linewidth = 0.5, colour = "grey20", na.rm = TRUE) + #Flemish standard per site
    geom_text(aes(y = label_y, label = label), vjust = -0.4, size = 2.3) + #values on bars
    geom_hline(data = oecd, aes(yintercept = y),
               linetype = "dotted", linewidth = 0.5, colour = "grey30") + #OECD = dotted
    geom_text(data = oecd, aes(x = Inf, y = Inf, label = label), inherit.aes = FALSE,
              hjust = 1.05, vjust = 1.3, size = 2.1, colour = "grey30") + 
    geom_point(data = depth, aes(x = short, y = y), inherit.aes = FALSE,
               shape = 95, size = 6) + 
    geom_text(data = panel_tags, aes(x = -Inf, y = Inf, label = tag), inherit.aes = FALSE,
              hjust = -0.3, vjust = 1.3, fontface = "bold", size = 3.5) + 
    facet_wrap(~ variable, scales = "free_y", ncol = 3, strip.position = "left") +
    scale_fill_manual(values = site_colours, guide = "none") +
    scale_y_continuous(expand = expansion(mult = c(0, 0.18))) +
    labs(x = NULL, y = NULL) +
    theme_FWME +
    theme(strip.placement = "outside",
          strip.background = element_blank(),
          strip.text = element_text(face = "plain", size = 9, hjust = 0.5),
          panel.spacing = unit(1, "lines")))
panel_tags <- data.frame(variable = factor(wq_labels, levels = wq_labels),
                         tag = paste0(letters[seq_along(wq_labels)], ")"))
ggsave("water_quality.png", p_wq, width = 9, height = 7)

#Diversity ----
fish_traits <- data.frame(species = colnames(fish_num),
                          type = c("Piscivore", "Benthivore", 
                                    "Planktivore", "Benthivore",
                                    "Planktivore", "Benthivore",
                                    "Planktivore", "Planktivore",
                                    "Planktivore", "Planktivore"),
                          native = c(TRUE, FALSE, TRUE, FALSE, TRUE, TRUE, TRUE,
                                     FALSE, FALSE, TRUE)) #FishBase

diversity_table <- data.frame(
  Site = sites,
  zoo_S = specnumber(zoo_taxa),
  zoo_H = round(diversity(zoo_taxa, "shannon"), 2),
  mi_S = specnumber(mi_num),
  mi_H = round(diversity(mi_num, "shannon"), 2),
  mi_N = rowSums(mi_num),
  fish_S = specnumber(fish_num),
  fish_H = round(diversity(fish_num, "shannon"), 2),
  fish_N = rowSums(fish_num),
  fish_nonnative = round(100 * rowSums(fish_num[, !fish_traits$native]) / rowSums(fish_num)), #% of catch
  macro_S = specnumber(macro_num),
  macro_cover = rowSums(macro_num),
  submerged = macro_num[, "Najas marina"],
  MMIF = trends$MMIF[trends$Year == 2026])
diversity_table
write.csv(diversity_table, "Table1_diversity.csv", row.names = FALSE)

#gamma richness: zooplankton 5, macroinverts 25, fish 10
c(zoo = sum(colSums(zoo_taxa) > 0), mi = sum(colSums(mi_num) > 0), fish = sum(colSums(fish_num) > 0))

#zooplankton composition (% of individuals)
round(100 * cbind(copepods = zoo_num[, "Cyclopoid Copepoda"] + zoo_num[, "nauplius larva"],
                  rotifers = zoo_num[, "Rotifera"]) / rowSums(zoo_num), 1)
#lakes: copepods + nauplii 94.3-97.5%; Molenbeek: rotifers 98.6%

#Similarities ----
S_Jaccard_mi <- round(1 - as.matrix(vegdist(mi_num, method = "jaccard", binary = TRUE)), 2)
S_Jaccard_mi #A2-A3 0.60, A4-Mb 0.30, A1 shares nothing
S_Jaccard_fish <- round(1 - as.matrix(vegdist(fish_num, method = "jaccard", binary = TRUE)), 2)
S_Jaccard_fish #A1-A3 0.67-0.71; A4 <= 0.20 with everything

#Feeding groups ----
#fish:
fish_type <- sapply(split(fish_traits$species, fish_traits$type),
                     function(sp) rowSums(fish_num[, sp, drop = FALSE]))
round(100 * fish_type / rowSums(fish_num)) #A1 60% benthivores; A2 77%, A3 91% planktivores

#macroinvertebrate: (Tachet et al. 2010)
ffg <- c("Asellidae" = "Shredder", "Baetis sp." = "Collector", "Bithynia tentaculata" = "Scraper",
         "Calopteryx sp." = "Predator", "Chaoboridae" = "Predator",
         "Chironomidae (non thummi-plumosus)" = "Collector", "Cloeon sp." = "Collector",
         "Corixa sp." = "Herbivore", "Corixidae (larvae) TS=5" = "Herbivore", "Cymatia sp." = "Predator",
         "Dytiscidae" = "Predator", "Gammarus sp." = "Shredder", "Glossiphonia sp." = "Predator",
         "Hesperocorixa sp." = "Herbivore", "Hydropsychidae" = "Filterer", "Lymnaea sp." = "Scraper",
         "Physa sp." = "Scraper", "Planorbarius corneus" = "Scraper", "Planorbis planorbis" = "Scraper",
         "Polycentropidae" = "Predator", "Sialis sp." = "Predator", "Sigara sp." = "Herbivore",
         "Sphaerium sp." = "Filterer", "Syrphidae" = "Collector", "Valvata piscinalis" = "Scraper")
colnames(mi_num)[!colnames(mi_num) %in% names(ffg)] 

mi_ffg <- sapply(split(colnames(mi_num), ffg[colnames(mi_num)]),
                 function(sp) rowSums(mi_num[, sp, drop = FALSE]))
mi_ffg

#Waterbirds ----
birds <- read_excel("Birds_Abdij_van_Park_2020-2026.xlsx", sheet = "Birds")
data(elton_birds, package = "traitdata") #EltonTraits 1.0 (Wilman et al., 2014)

birds <- read_excel("Birds_Abdij_van_Park_2020-2026.xlsx", sheet = "Birds") %>%
  select(species, common_name, n_obs, n_individuals, origin, elton_name) %>% #guild is recalculated below
  left_join(elton_birds %>%
              select(elton_name = scientificNameStd, Diet.5Cat, Diet.Vfish, Diet.Inv),
            by = "elton_name") %>%
  mutate(guild = recode(Diet.5Cat,
                        PlantSeed = "herbivore",
                        Invertebrate = "invertivore",
                        VertFishScav = "piscivore/carnivore",
                        Omnivore = "omnivore"))

birds %>% filter(is.na(Diet.5Cat)) #should be empty: every species matched

birds %>% count(origin) #6 exotic species
birds %>% filter(origin == "exotic") %>% select(common_name, n_obs, n_individuals)

(p_birds <- birds %>%
    slice_max(n_obs, n = 20) %>% #top 20, so the exotic species are included
    mutate(label = ifelse(origin == "exotic", paste0(species, " *"), species)) %>% #* = non-native
    ggplot(aes(x = n_obs, y = reorder(label, n_obs), fill = guild)) +
    geom_col(width = 0.7) +
    scale_fill_manual(values = c('piscivore/carnivore' = "#2a78d6", herbivore = "#1baf7a",
                                invertivore = "#6250d6", omnivore = "orchid3"),
                      name = "Feeding type") +
    labs(x = "Number of observations (2020\u20132026)", y = NULL) +
    theme_FWME +
    theme(legend.position = c(0.8, 0.3),
          axis.text.y = element_text(face = "italic"))) #species names in italics
ggsave("waterbirds.png", p_birds, width = 6, height = 4.5, dpi = 300,
       bg = "white", device = ragg::agg_png)
