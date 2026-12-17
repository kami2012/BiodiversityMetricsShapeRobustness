rm(list = ls(all = TRUE))
Sys.setenv(LANG = "en")

library(dplyr)
library(ggplot2)


## ============================================================================ ##
## Calculate and plot species rank-frequency distributions
## ============================================================================ ##


#--------------
## Load data ##
#--------------

paths <- c(
  "Experts" = "Data/1_experts/betadiv/com_td.csv",
  
  "RFCx-0.5" = "Data/2_rainforest_connection/Threshold_0.5/betadiv/com_td.csv",
  "RFCx-0.9" = "Data/2_rainforest_connection/Threshold_0.9/betadiv/com_td.csv",
  
  "BirdNET-0.5" = "Data/3_birdNET/Threshold_0.5/betadiv/com_td.csv",
  "BirdNET-0.9" = "Data/3_birdNET/Threshold_0.9/betadiv/com_td.csv",
  
  "BirdNET-R-0.5" = "Data/4_birdNET_retrained/Threshold_0.5/betadiv/com_td.csv",
  "BirdNET-R-0.9" = "Data/4_birdNET_retrained/Threshold_0.9/betadiv/com_td.csv",
  
  "Perch-0.5" = "Data/5_perch/Threshold_0.5/betadiv/com_td.csv"
)

stopifnot(all(file.exists(paths)))


calculate_rank_frequency <- function(path, pipeline) {
  
  # Load community data
  com <- read.csv(path, check.names = FALSE)
  
  # Harmonize recording identifier
  if ("file" %in% names(com)) {
    names(com)[names(com) == "file"] <- "filename"
  }
  
  # Expected number of recordings per plot
  n_expected <- if (pipeline == "Experts") 28 else 1248
  
  # Validate sampling effort
  stopifnot(
    all(c("filename", "plot") %in% names(com)),
    nrow(com) == 85 * n_expected,
    !anyNA(com$filename),
    !anyNA(com$plot),
    length(unique(com$plot)) == 85,
    all(table(com$plot) == n_expected),
    !anyDuplicated(com[, c("filename", "plot")])
  )
  
  # Extract species data
  species <- as.matrix(
    com[, !names(com) %in% c("filename", "plot")]
  )
  
  # Validate presence-absence data
  stopifnot(
    is.numeric(species),
    !anyNA(species),
    all(species %in% c(0, 1)),
    !anyDuplicated(colnames(species))
  )
  
  # Calculate incidence frequencies
  incidence <- colSums(species)
  
  # Create rank-frequency distribution
  data.frame(
    pipeline = pipeline,
    species = names(incidence),
    incidence = as.numeric(incidence),
    frequency = as.numeric(incidence) / nrow(com) * 100
  ) %>%
    filter(incidence > 0) %>%
    arrange(desc(frequency)) %>%
    mutate(rank = row_number())
}

rank_data <- bind_rows(
  lapply(names(paths), function(pipeline) {
    calculate_rank_frequency(
      path = paths[[pipeline]],
      pipeline = pipeline
    )
  })
)

rank_summary <- rank_data %>%
  group_by(pipeline) %>%
  summarise(
    n_species = n(),
    min_frequency = min(frequency),
    median_frequency = median(frequency),
    max_frequency = max(frequency),
    .groups = "drop"
  )


#------------------------------- 
## Plot rank-frequency curves ##
#-------------------------------

rank_data <- rank_data %>%
  mutate(
    model = sub("-0\\.[59]$", "", pipeline),
    threshold = case_when(
      pipeline == "Experts" ~ "Experts",
      grepl("-0.5$", pipeline) ~ "0.5",
      grepl("-0.9$", pipeline) ~ "0.9"
    ),
    model = factor(
      model,
      levels = c("Experts", "BirdNET", "BirdNET-R",
                 "RFCx", "Perch")
    )
  )

model_colors <- c(
  "Experts"   = "black",
  "BirdNET"   = "#1f78b4",
  "BirdNET-R" = "#6a3d9a",
  "RFCx"      = "#33a02c",
  "Perch"     = "#e66101"
)

p_rank <- ggplot(
  rank_data,
  aes(
    x = rank,
    y = frequency,
    color = model,
    linetype = threshold,
    group = pipeline
  )
) +
  geom_line(linewidth = 0.9) +
  scale_color_manual(
    values = model_colors,
    name = "Classifier"
  ) +
  scale_linetype_manual(
    values = c(
      "Experts" = "solid",
      "0.5" = "solid",
      "0.9" = "dashed"
    ),
    breaks = c("0.5", "0.9"),
    name = "Confidence threshold"
  ) +
  scale_y_log10(
    breaks = c(0.001, 0.01, 0.1, 1, 10),
    labels = c("0.001", "0.01", "0.1", "1", "10")
  ) +
  scale_x_continuous(
    breaks = seq(0, 350, 50)
  ) +
  labs(
    x = "Species rank",
    y = "Incidence frequency (%)"
  ) +
  theme_bw(base_size = 12) +
  theme(
    panel.grid.minor = element_blank(),
    legend.position = "right"
  )

print(p_rank)


ggsave(
  filename = "Plots/species_rank_frequency.png",
  plot = p_rank,
  width = 180,
  height = 120,
  units = "mm",
  dpi = 1000,
  bg = "white"
)