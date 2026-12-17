rm(list = ls(all = TRUE))
Sys.setenv(LANG = "en")

library(dplyr)
library(ggplot2)
library(tidyr)
library(stringr)


## ============================================================================ ##
## Comparison between expert-derived and automated detections
## ============================================================================ ##


#--------------
## Load data ##
#--------------

experts <- read.csv2("Data/1_experts/detections_freile_gelis_2021_2022_birds_dummy_pivot_reordered.csv")

birdnet_05 <- read.csv2("Data/3_birdNET/Threshold_0.5/birdNET_threshold05.csv") 
birdnet_05_expertset <- read.csv2("Data/3_birdNET/Threshold_0.5/birdNET_expert-set_threshold05.csv")
birdnet_09 <- read.csv2("Data/3_birdNET/Threshold_0.9/birdNET_threshold09.csv") 
birdnet_09_expertset <- read.csv2("Data/3_birdNET/Threshold_0.9/birdNET_expert-set_threshold09.csv")

birdnetRe_05 <- read.csv2("Data/4_birdNET_retrained/Threshold_0.5/birdNET_retrained_threshold05.csv") 
birdnetRe_05_expertset <- read.csv2("Data/4_birdNET_retrained/Threshold_0.5/birdNET_retrained_expert-set_threshold05.csv")
birdnetRe_09 <- read.csv2("Data/4_birdNET_retrained/Threshold_0.9/birdNET_retrained_threshold09.csv") 
birdnetRe_09_expertset <- read.csv2("Data/4_birdNET_retrained/Threshold_0.9/birdNET_retrained_expert-set_threshold09.csv")

rfc_05 <- read.csv2("Data/2_rainforest_connection/Threshold_0.5/rainforestConnect_threshold05.csv") 
rfc_05_expertset <- read.csv2("Data/2_rainforest_connection/Threshold_0.5/rfc_expert-set_threshold05.csv")
rfc_09 <- read.csv2("Data/2_rainforest_connection/Threshold_0.9/rainforestConnect_threshold09.csv") 
rfc_09_expertset <- read.csv2("Data/2_rainforest_connection/Threshold_0.9/rfc_expert-set_threshold09.csv")

perch_05 <- read.csv2("Data/5_perch/Threshold_0.5/perch_threshold05.csv") 
perch_05_expertset <- read.csv2("Data/5_perch/Threshold_0.5/perch_expert-set_threshold05.csv")




# Calculate species richness per plot
get_richness <- function(dat, method) {
  dat %>%
    select(-filename) %>%
    group_by(plot) %>%
    summarise(
      across(everything(), ~ as.integer(any(.x > 0, na.rm = TRUE))),
      .groups = "drop"
    ) %>%
    mutate(richness = rowSums(pick(-plot)),
           method = method) %>%
    select(plot, method, richness)
}

richness_all <- bind_rows(
  get_richness(experts, "Experts"),
  get_richness(birdnet_05, "BirdNET_0.5"),
  get_richness(birdnet_05_expertset, "BirdNET_0.5_expertset"),
  get_richness(birdnet_09, "BirdNET_0.9"),
  get_richness(birdnet_09_expertset, "BirdNET_0.9_expertset"),
  get_richness(birdnetRe_05, "BirdNET-R_0.5"),
  get_richness(birdnetRe_05_expertset, "BirdNET-R_0.5_expertset"),
  get_richness(birdnetRe_09, "BirdNET-R_0.9"),
  get_richness(birdnetRe_09_expertset, "BirdNET-R_0.9_expertset"),
  get_richness(rfc_05, "RFCx_0.5"),
  get_richness(rfc_05_expertset, "RFCx_0.5_expertset"),
  get_richness(rfc_09, "RFCx_0.9"),
  get_richness(rfc_09_expertset, "RFCx_0.9_expertset"),
  get_richness(perch_05, "Perch_0.5"),
  get_richness(perch_05_expertset, "Perch_0.5_expertset"),
)



model_cols <- c(
  "BirdNET" = "#1f78b4",
  "BirdNET-R" = "#6a3d9a",
  "RFCx" = "#33a02c",
  "Perch" = "#e66101"
)

# Prepare plotting data
richness_plot <- bind_rows(
  richness_all %>%
    filter(method != "Experts") %>%
    mutate(
      model = str_extract(method, "^[^_]+"),
      sampling = str_remove(method, "^[^_]+_"),
      fill_group = model
    ),
  richness_all %>%
    filter(method == "Experts") %>%
    crossing(model = names(model_cols)) %>%
    mutate(sampling = "Experts", fill_group = "Experts")
) %>%
  mutate(
    model = factor(model, levels = names(model_cols)),
    sampling = factor(sampling, levels = c(
      "Experts", "0.5", "0.5_expertset", "0.9", "0.9_expertset"
    )),
    alpha_group = if_else(str_detect(sampling, "expertset"),
                          "Subset", "Full")
  )

# Visualisation
ggplot(richness_plot, aes(x = sampling, y = richness)) +
  geom_line(aes(group = plot),
            colour = "grey60", alpha = 0.2, linewidth = 0.3) +
  geom_boxplot(aes(fill = fill_group, alpha = alpha_group),
               outlier.shape = NA, width = 0.6) +
  geom_point(size = 0.8, alpha = 0.4) +
  facet_wrap(
    ~ model, ncol = 2, scales = "free_x",
    labeller = as_labeller(c(
      "BirdNET"   = "(a) BirdNET",
      "BirdNET-R" = "(b) BirdNET-R",
      "RFCx"      = "(c) RFCx",
      "Perch"     = "(d) Perch"
    ))
  ) +
  scale_alpha_manual(values = c("Full" = 1, "Subset" = 0.3)) +
  scale_fill_manual(values = c("Experts" = "grey60", model_cols)) +
  scale_x_discrete(labels = c(
    "Experts"       = "Experts",
    "0.5"           = "0.5\nExtended",
    "0.5_expertset" = "0.5\nMatched",
    "0.9"           = "0.9\nExtended",
    "0.9_expertset" = "0.9\nMatched"
  )) +
  labs(x = NULL, y = "Number of species detected per plot") +
  theme_classic() +
  theme(
    legend.position = "none",
    strip.background = element_blank(),
    strip.text = element_text(face = "bold", size = 12),
    panel.spacing = grid::unit(1, "lines")
  )

ggsave("Plots/species_richness_expert_set.png", width = 10, height = 8,
       units = "in", dpi = 300)
