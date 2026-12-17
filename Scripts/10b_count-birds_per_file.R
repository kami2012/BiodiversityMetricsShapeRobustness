rm(list=ls(all=TRUE))
Sys.setenv(LANG = "en")
 

library(ggplot2)
library(dplyr)

## ============================================================================================================ ##
## Number of birds per file detected by experts and CNN models 


#--------------
## Load data ##
#--------------

# Experts
experts <- read.csv2("Data/1_experts/detections_freile_gelis_2021_2022_birds_dummy_pivot_reordered.csv", stringsAsFactors = FALSE)


# BirdNET
birdnet_05 <- read.csv2("Data/3_birdNET/Threshold_0.5/birdNET_expert-set_threshold05.csv", stringsAsFactors = FALSE)
birdnet_09 <- read.csv2("Data/3_birdNET/Threshold_0.9/birdNET_expert-set_threshold09.csv", stringsAsFactors = FALSE)
birdnetRe_05 <- read.csv2("Data/4_birdNET_retrained/Threshold_0.5/birdNET_retrained_expert-set_threshold05.csv", stringsAsFactors = FALSE)
birdnetRe_09 <- read.csv2("Data/4_birdNET_retrained/Threshold_0.9/birdNET_retrained_expert-set_threshold09.csv", stringsAsFactors = FALSE)
rfc_05 <- read.csv2("Data/2_rainforest_connection/Threshold_0.5/rfc_expert-set_threshold05.csv", stringsAsFactors = FALSE)
rfc_09 <- read.csv2("Data/2_rainforest_connection/Threshold_0.9/rfc_expert-set_threshold09.csv", stringsAsFactors = FALSE)
perch_05 <- read.csv2("Data/5_perch/Threshold_0.5/perch_expert-set_threshold05.csv", stringsAsFactors = FALSE)

#--------------
## Calculate birds per file ##
#--------------

# Combine datasets
df_list <- list(
  Experts      = experts,
  BirdNET_05   = birdnet_05,
  BirdNET_09   = birdnet_09,
  BirdNET_R_05 = birdnetRe_05,
  BirdNET_R_09 = birdnetRe_09,
  RFCx_05      = rfc_05,
  RFCx_09      = rfc_09,
  Perch_05     = perch_05
)

# Calculate species richness per recording
df_long <- bind_rows(
  lapply(names(df_list), function(name) {
    
    dat <- df_list[[name]]
    
    data.frame(
      Configuration = name,
      birds_per_file = rowSums(
        dat[, 3:ncol(dat), drop = FALSE] > 0,
        na.rm = TRUE
      )
    )
  })
)


df_long <- df_long %>%
  mutate(
    Model = case_when(
      Configuration == "Experts" ~ "Experts",
      Configuration %in% c(
        "BirdNET_05", "BirdNET_09"
      ) ~ "BirdNET",
      Configuration %in% c(
        "BirdNET_R_05", "BirdNET_R_09"
      ) ~ "BirdNET-R",
      Configuration %in% c(
        "RFCx_05", "RFCx_09"
      ) ~ "RFCx",
      Configuration == "Perch_05" ~ "Perch"
    ),
    Threshold = case_when(
      Configuration == "Experts" ~ "Expert",
      grepl("_05$", Configuration) ~ "0.5",
      grepl("_09$", Configuration) ~ "0.9"
    ),
    Configuration = factor(
      Configuration,
      levels = c(
        "Experts",
        "BirdNET_05",
        "BirdNET_09",
        "BirdNET_R_05",
        "BirdNET_R_09",
        "RFCx_05",
        "RFCx_09",
        "Perch_05"
      )
    ),
    Model = factor(
      Model,
      levels = c(
        "Experts",
        "BirdNET",
        "BirdNET-R",
        "RFCx",
        "Perch"
      )
    ),
    Threshold = factor(
      Threshold,
      levels = c("Expert", "0.5", "0.9")
    )
  )

# Define colors for each model
model_cols <- c(
  "BirdNET" = "#1f78b4",
  "BirdNET-R" = "#6a3d9a",
  "RFCx" = "#33a02c",
  "Perch" = "#e66101"
)

p <- ggplot(
  df_long,
  aes(
    x = Configuration,
    y = birds_per_file,
    fill = Model,
    alpha = Threshold
  )
) +
  geom_boxplot(
    width = 0.65,
    outlier.colour = "grey40",
    outlier.size = 0.8
  ) +
  scale_fill_manual(
    values = model_cols
  ) +
  scale_alpha_manual(
    values = c(
      "Expert" = 0.8,
      "0.5" = 0.8,
      "0.9" = 0.35
    )
  ) +
  scale_x_discrete(
    labels = c(
      "Experts"      = "Experts",
      "BirdNET_05"   = "BirdNET\n0.5",
      "BirdNET_09"   = "BirdNET\n0.9",
      "BirdNET_R_05" = "BirdNET-R\n0.5",
      "BirdNET_R_09" = "BirdNET-R\n0.9",
      "RFCx_05"      = "RFCx\n0.5",
      "RFCx_09"      = "RFCx\n0.9",
      "Perch_05"     = "Perch\n0.5"
    )
  ) +
  labs(
    x = NULL,
    y = "Number of species detected per file",
    fill = NULL,
    alpha = "Confidence threshold"
  ) +
  theme_classic(base_size = 11) +
  theme(
    legend.position = "none",
    axis.text.x = element_text(
      size = 9,
      colour = "black"
    ),
    axis.text.y = element_text(
      colour = "black"
    )
  )

p


ggsave(
  filename = "Plots/Species_richness_per_file.png",
  plot = p,
  width = 180,
  height = 100,
  units = "mm",
  dpi = 600,
  bg = "white"
)














# Plot boxplot
p <- ggplot(df_long, aes(x = Model, y = birds_per_file, fill = Model)) +
  geom_boxplot(alpha = 0.7, outlier.colour = "grey40", outlier.size = 1) +
  theme_bw() +
  labs(title = "Number of bird species detected per 2-min recording",
       x = "Model",
       y = "Number of species detected") +
  scale_fill_manual(values = colors) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1),
        legend.position = "none")

ggsave("Plots/birds_per_file_boxplot.png", plot = p, width = 8, height = 5, dpi = 300)


