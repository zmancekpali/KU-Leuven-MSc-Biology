#######################################################################
#             Freshwater Ecology – Abdij van Park 2026                #
#                             Group 1                                 #
#######################################################################

#WD
setwd("~/Desktop/KU Leuven/FWME") #on mackbook: /Users/zojamancekpali/Desktop/KU Leuven/FWME
getwd()

#Libraries
library("vegan")
library("readxl")
library("dplyr")
library("tidyr")
library("ggplot2")
library("patchwork")

#Data ----
file <- "Dataset Abdij van Park - 2026.xlsx"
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
  m
}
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

trend_plot <- function(variable, strip, log = FALSE) {
  p <- trends %>%
    filter(!is.na(.data[[variable]])) %>%
    mutate(strip = strip) %>%
    ggplot(aes(x = Year, y = .data[[variable]], colour = Site, shape = Site, fill = Site)) +
    geom_line(linewidth = 0.7) +
    geom_point(size = 1.8) +
    facet_wrap(~ strip) +
    scale_colour_manual(values = site_colours) +
    scale_fill_manual(values = site_colours) +
    scale_shape_manual(values = c(16, 15, 17, 18, 25)) +
    scale_x_continuous(breaks = c(2020, 2022, 2024, 2026)) +
    labs(x = NULL, y = NULL) +
    theme_FWME
  if (log) p <- p + scale_y_log10()
  p
}

mmif_classes <- data.frame(ymin = c(0, 0.275, 0.475, 0.675),
                           ymax = c(0.275, 0.475, 0.675, 0.8),
                           fill = c("#f6d6d6", "#fbe3cc", "#fbf1c8", "#ddefd8"),
                           label = c("Bad", "Poor", "Moderate", "Good"))

p_mmif <- trend_plot("MMIF", "MMIF")
p_mmif$layers <- c(geom_rect(data = mmif_classes, aes(xmin = -Inf, xmax = Inf, ymin = ymin, ymax = ymax),
                             fill = mmif_classes$fill, inherit.aes = FALSE), p_mmif$layers) #bands behind lines
(p_mmif <- p_mmif +
    annotate("text", x = 2026.6, y = (mmif_classes$ymin + mmif_classes$ymax) / 2,
             label = mmif_classes$label, hjust = 0, size = 2, colour = "grey40") +
    coord_cartesian(ylim = c(0, 0.8), clip = "off") +
    theme(plot.margin = margin(5, 22, 5, 5)))
ggsave("mmif_overtime.png", p_mmif)

(p_trends <- (p_mmif | trend_plot("Snell", "Snell's depth (cm)") |
                trend_plot("TP", "Total P (mg/L)") |
                trend_plot("Fish", "Fish catch (n, log)", log = TRUE)) +
    plot_layout(guides = "collect") &
    theme(legend.position = "bottom", legend.title = element_blank()))
ggsave("trends.png", p_trends, width = 10, height = 4)

#Water quality ----
wq_labels <- c(Chl = "Chlorophyll a (µg/L)", PC = "Phytoch=yanin (µg/L)", 
               TP = "Total P (mg/L)", TN = "Total N (mg/L)",
               Snell = "Snell's depth (cm)", O2 = "Dissolved O2 (mg/L)")

wq_long <- environment %>%
  select(Site, all_of(names(wq_labels))) %>%
  pivot_longer(-Site, names_to = "variable", values_to = "value") %>%
  mutate(variable = factor(wq_labels[variable], levels = wq_labels),
         short = factor(sites_short[match(Site, sites)], levels = sites_short),
         label = case_when(is.na(value) ~ "<16*",
                           value < 1 ~ sprintf("%.2f", value),
                           value < 100 ~ sprintf("%.1f", value),
                           TRUE ~ sprintf("%.0f", value)))

oecd <- data.frame(variable = factor(wq_labels[c("Chl", "TP")], levels = wq_labels),
                   y = c(25, 0.1),
                   label = c("OECD hypertrophic (>25)", "OECD hypertrophic (>0.1)")) #OECD 1982
depth <- data.frame(variable = factor(unname(wq_labels["Snell"]), levels = wq_labels),
                    short = factor(sites_short, levels = sites_short),
                    y = environment$max_depth)

(p_wq <- ggplot(wq_long, aes(x = short, y = value, fill = Site)) +
    geom_col(width = 0.72, colour = "white", na.rm = TRUE) + #A3 TN is NA
    geom_text(aes(y = replace_na(value, 0), label = label), vjust = -0.4, size = 2.3) + #values on bars
    geom_hline(data = oecd, aes(yintercept = y),
               linetype = "dashed", linewidth = 0.4, colour = "grey30") +
    geom_text(data = oecd, aes(x = Inf, y = Inf, label = label), inherit.aes = FALSE,
              hjust = 1.05, vjust = 1.3, size = 2.1, colour = "grey30") + #top-right, inside the panel
    geom_point(data = depth, aes(x = short, y = y), inherit.aes = FALSE,
               shape = 95, size = 6) + #dash = max water depth
    facet_wrap(~ variable, scales = "free_y", ncol = 3) + #own y-axis per panel
    scale_fill_manual(values = site_colours, guide = "none") +
    scale_y_continuous(expand = expansion(mult = c(0, 0.18))) +
    labs(x = NULL, y = NULL) +
    theme_FWME)
ggsave("water_quality.png", p_wq)

#Diversity ----
fish_traits <- data.frame(species = colnames(fish_num),
                          type = c("Piscivore", "Benthivore", 
                                    "Planktivore", "Benthivore",
                                    "Planktivore", "Benthivore",
                                    "Planktivore", "Planktivore",
                                    "Planktivore", "Planktivore"),
                          native = c(TRUE, FALSE, TRUE, FALSE, TRUE, TRUE, TRUE,
                                     FALSE, FALSE, TRUE))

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

#Functional groups ----
#fish feeding types (n per type)
fish_type <- sapply(split(fish_traits$species, fish_traits$type),
                     function(sp) rowSums(fish_num[, sp, drop = FALSE]))
round(100 * fish_type / rowSums(fish_num)) #A1 60% benthivores; A2 77%, A3 91% planktivores

#macroinvertebrate functional feeding groups (Tachet et al. 2010)
ffg <- c("Asellidae" = "Shredder", "Baetis sp." = "Collector", "Bithynia tentaculata" = "Scraper",
         "Calopteryx sp." = "Predator", "Chaoboridae" = "Predator",
         "Chironomidae (non thummi-plumosus)" = "Collector", "Cloeon sp." = "Collector",
         "Corixa sp." = "Herbivore", "Corixidae (larvae) TS=5" = "Herbivore", "Cymatia sp." = "Predator",
         "Dytiscidae" = "Predator", "Gammarus sp." = "Shredder", "Glossiphonia sp." = "Predator",
         "Hesperocorixa sp." = "Herbivore", "Hydropsychidae" = "Filterer", "Lymnaea sp." = "Scraper",
         "Physa sp." = "Scraper", "Planorbarius corneus" = "Scraper", "Planorbis planorbis" = "Scraper",
         "Polycentropidae" = "Predator", "Sialis sp." = "Predator", "Sigara sp." = "Herbivore",
         "Sphaerium sp." = "Filterer", "Syrphidae" = "Collector", "Valvata piscinalis" = "Scraper")
colnames(mi_num)[!colnames(mi_num) %in% names(ffg)] #should be empty (all taxa have a group)

mi_ffg <- sapply(split(colnames(mi_num), ffg[colnames(mi_num)]),
                 function(sp) rowSums(mi_num[, sp, drop = FALSE]))
mi_ffg #predators only in A4 and Mb; Mb dominated by filterers (Hydropsychidae)

#Foodwebs ----
nodes <- data.frame(
  id = c("birds", "pisc", "ben", "plank", "invpred", "detr", "zoo", "graz", "detritus", "phyto", "macro"),
  label = c("Piscivorous birds", "Piscivorous fish", "Benthivorous fish", "Planktivorous fish",
            "Invert. predators", "Detritivores", "Zooplankton", "Grazers & scrapers",
            "Detritus", "Phytoplankton", "Macrophytes"),
  x = c(3.2, 6.8, 1.6, 5, 8.4, 1.6, 5, 8.4, 1.6, 5, 8.4),
  y = c(9.1, 9.1, 6.7, 6.7, 6.7, 4.3, 4.3, 4.3, 1.7, 1.7, 1.7), #trophic level
  colour = c("#6250d6", "#6250d6", "#eb6834", "#eb6834", "#e87ba4",
             "#1baf7a", "#2a78d6", "#1baf7a", "#8a6d3b", "#008300", "#008300"))

edges <- data.frame( #from = prey/resource, to = consumer
  from = c("phyto", "phyto", "macro", "detritus", "detr", "graz", "zoo", "zoo",
           "detr", "graz", "invpred", "macro", "plank", "plank", "ben", "ben"),
  to = c("zoo", "graz", "graz", "detr", "ben", "ben", "plank", "invpred",
         "invpred", "invpred", "plank", "plank", "pisc", "birds", "birds", "pisc"))

catch <- rowSums(fish_num)
fw_value <- data.frame(Site = sites, #value behind each box
                       birds = 1, #present at the site, not quantified
                       pisc = fish_type[, "Piscivore"],
                       ben = fish_type[, "Benthivore"],
                       plank = fish_type[, "Planktivore"],
                       invpred = mi_ffg[, "Predator"],
                       detr = mi_ffg[, "Shredder"] + mi_ffg[, "Collector"] + mi_ffg[, "Filterer"],
                       zoo = rowSums(zoo_num),
                       graz = mi_ffg[, "Scraper"] + mi_ffg[, "Herbivore"],
                       detritus = 1,
                       phyto = environment$Chl,
                       macro = rowSums(macro_num))

fw_text <- fw_value %>% #text under each box
  transmute(Site,
            birds = "qualitative",
            pisc = ifelse(pisc > 0, sprintf("eel %d (%.0f%%)", pisc, 100 * pisc / catch), "absent"),
            ben = ifelse(ben > 0, sprintf("%d (%.0f%%)", ben, 100 * ben / catch), "absent"),
            plank = ifelse(plank > 0, sprintf("%d (%.0f%%)", plank, 100 * plank / catch), "absent"),
            invpred = ifelse(invpred > 0, paste(invpred, "ind."), "absent"),
            detr = ifelse(detr > 0, paste(detr, "ind."), "absent"),
            zoo = sprintf("%.0f ind./L, no Daphnia", zoo),
            graz = ifelse(graz > 0, paste(graz, "ind."), "absent"),
            detritus = ifelse(Site == "Molenbeek", "leaf litter (85% canopy)",
                              paste0("sludge ", environment$sludge, " cm")),
            phyto = sprintf("Chl a %.0f µg/L", phyto),
            macro = ifelse(macro > 0, sprintf("%d%% cover, %d%% subm.",
                                              macro, macro_num[, "Najas marina"]), "absent"))

panel_titles <- c("Abdij 1" = "(a) Abdij 1: Benthivore-dominated",
                  "Abdij 2" = "(b) Abdij 2; Planktivore-dominated",
                  "Abdij 3" = "(c) Abdij 3: Planktivore-dominated",
                  "Abdij 4" = "(d) Abdij 4: Fish-poor, invertebrate predators",
                  "Molenbeek" = "(e) Molenbeek: Detritus-based stream")

box_w <- 3.0 #box width
box_h <- 1.35 #box height

node_df <- fw_value %>%
  pivot_longer(-Site, names_to = "id", values_to = "value") %>%
  group_by(id) %>%
  mutate(rel = if (id[1] == "zoo") log10(value + 1) / max(log10(value + 1)) else value / max(value), #relative to other sites
         rel = case_when(id == "birds" ~ 0.5, id == "detritus" ~ 0.6, TRUE ~ rel)) %>%
  ungroup() %>%
  left_join(pivot_longer(fw_text, -Site, names_to = "id", values_to = "sub"), by = c("Site", "id")) %>%
  left_join(nodes, by = "id") %>%
  mutate(present = value > 0,
         fill = ifelse(present & id != "birds", scales::alpha(colour, 0.18 + 0.62 * rel), "white"),
         border = ifelse(present, colour, "grey70"),
         text_colour = ifelse(present, "black", "grey60"),
         box_line = ifelse(present, "solid", "dashed"), #dashed box = absent
         panel = factor(panel_titles[Site], levels = panel_titles))

edge_df <- edges %>%
  crossing(Site = sites) %>% #every link for every site
  left_join(select(node_df, Site, from = id, x0 = x, y0 = y, p0 = present, rel), by = c("Site", "from")) %>%
  left_join(select(node_df, Site, to = id, x1 = x, y1 = y, p1 = present), by = c("Site", "to")) %>%
  filter(p0, p1) %>% #only links between groups that are present
  mutate(flat = y0 == y1, #invert. predators -> fish is horizontal
         xs = ifelse(flat, x0 - box_w / 2, x0),
         xe = ifelse(flat, x1 + box_w / 2, x1),
         ys = ifelse(flat, y0 - 0.45, y0 + box_h / 2),
         ye = ifelse(flat, y1 - 0.45, y1 - box_h / 2),
         width = 0.3 + 1.1 * pmin(1, rel), #arrow width = prey abundance
         panel = factor(panel_titles[Site], levels = panel_titles))

benthivore_df <- node_df %>% #sediment resuspension + P release by benthivores
  filter(id == "ben", present) %>%
  transmute(panel, x = x + box_w / 2, y = y - 0.35,
            xend = 5 - box_w / 2, yend = 1.7 + 0.35, width = 0.3 + 1.1 * rel)

(p_foodweb <- ggplot() +
    geom_segment(data = edge_df, aes(x = xs, y = ys, xend = xe, yend = ye, linewidth = width),
                 colour = "grey50", arrow = arrow(length = unit(1.3, "mm"), type = "closed")) +
    geom_curve(data = benthivore_df, aes(x = x, y = y, xend = xend, yend = yend, linewidth = width),
               colour = "#e34948", linetype = "dashed", curvature = -0.12,
               arrow = arrow(length = unit(1.3, "mm"), type = "closed")) +
    geom_tile(data = node_df, aes(x = x, y = y, fill = fill, colour = border, linetype = box_line),
              width = box_w, height = box_h, linewidth = 0.35) +
    geom_text(data = node_df, aes(x = x, y = y + 0.22, label = label, colour = text_colour),
              fontface = "bold", size = 2) +
    geom_text(data = node_df, aes(x = x, y = y - 0.32, label = sub, colour = text_colour), size = 1.8) +
    scale_fill_identity() +
    scale_colour_identity() +
    scale_linetype_identity() +
    scale_linewidth_identity() +
    facet_wrap(~ panel, ncol = 2) +
    coord_cartesian(xlim = c(-0.2, 10.2), ylim = c(0.7, 10)) +
    #labs(caption = paste("Grey arrows: feeding links (prey → consumer), width ∝ prey abundance.",
                         #"Red dashed: benthivore sediment resuspension & P release.",
                         #"\nFill intensity ∝ abundance relative to other sites; dashed grey box = absent in 2026;",
                         #"piscivorous birds recorded as present only.")) +
    theme_void(base_size = 8) +
    theme(strip.text = element_text(face = "bold", hjust = 0, size = 8, margin = margin(b = 2)),
          plot.caption = element_text(hjust = 0, size = 7, colour = "grey30"),
          plot.background = element_rect(fill = "white", colour = NA)))
ggsave("food_webs.png", p_foodweb, width = 7.2, height = 7.4, dpi = 300, bg = "white")
