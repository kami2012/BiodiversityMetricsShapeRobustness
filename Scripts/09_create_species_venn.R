rm(list=ls(all=TRUE))
Sys.setenv(LANG = "en")

library(ggvenn)
library(ggplot2)

## ============================================================================================================ ##
## Check overlap between the species that the different models could detect 


#--------------
## Load data ##
#--------------

birdNET <- read.csv("Data/3_birdNET/Threshold_0.5/birdNET_threshold05.csv", sep=";", row.names = NULL) 
  
birdNETRe <- read.csv("Data/4_birdNET_retrained/Threshold_0.5/birdNET_retrained_threshold05.csv", sep=";", row.names = NULL) 
  
rfc <- read.csv("Data/2_rainforest_connection/Threshold_0.5/rainforestConnect_threshold05.csv", sep=";", row.names = NULL) 


## Standardize bird names
# Load mapping
bird_name_mapping <- read.table("Data/birdnet_rfc_birdNamesMapping.csv", header=T, check.names = F,sep=";")

# Create a named vector for renaming
rename_vector <- setNames(bird_name_mapping$avonet, bird_name_mapping$rfc_birdnet)


# Remove metadata columns 
cols_rfc <- colnames(rfc)[-c(1:2)]
cols_birdNET <- colnames(birdNET)[-c(1:2)]
cols_birdNETRe <- colnames(birdNETRe)[-c(1:2)]

# Apply name mapping
sp_rfc <- ifelse(cols_rfc %in% names(rename_vector),
                 rename_vector[cols_rfc],
                 cols_rfc)

sp_birdNET <- ifelse(cols_birdNET %in% names(rename_vector),
                     rename_vector[cols_birdNET],
                     cols_birdNET)

sp_birdNETRe <- ifelse(cols_birdNETRe %in% names(rename_vector),
                       rename_vector[cols_birdNETRe],
                       cols_birdNETRe)


# Combine into a list for Venn
species_sets <- list(
  BirdNET      = sp_birdNET,
  BirdNET_retrained   = sp_birdNETRe,
  RFCx          = sp_rfc
)

p <- ggvenn(
  species_sets,
  fill_color = c("#1f78b4", "#6a3d9a", "#33a02c"),
  stroke_size = 0.5,
  set_name_size = 4,
)

# Force white background and remove grid
p <- p + theme_void() +
  theme(plot.background = element_rect(fill = "white", color = NA))

# Save as PNG
ggsave("Plots/venn_species.png", width = 6, height = 6, dpi = 300)
