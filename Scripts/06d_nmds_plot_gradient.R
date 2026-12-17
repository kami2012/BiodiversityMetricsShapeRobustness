rm(list = ls(all = TRUE))
Sys.setenv(LANG = "en")

library(vegan)
library(dplyr)


## ================================================================================================ ##
## Plot NMDS configurations aligned to the dominant recovery axis
## ================================================================================================ ##


#--------------
## Load data ##
#--------------

# Load NMDS coordinates and dominant axis information
nmds_complete <- readRDS(
  "Data/nmds_complete.rds"
)


# Load plot metadata
categories <- read.csv(
  "Data/plot_information.csv",
  stringsAsFactors = FALSE
)


#--------------------------------
## Select NMDS configurations ##
#--------------------------------

selected_diversity <- "TD"

selected_hill_order <- "q1"

selected_threshold <- "0.5"


# Select relevant NMDS configurations
nmds_selected <- nmds_complete %>%
  filter(
    diversity == selected_diversity,
    hill_order == selected_hill_order,
    threshold %in% c("Expert", selected_threshold)
  )


# Inspect dominant axes
axis_information <- nmds_selected %>%
  distinct(
    configuration,
    model,
    threshold,
    dominant_axis,
    rho_age
  )


#---------------------------
## Prepare plot metadata ##
#---------------------------

categories_simplified <- categories %>%
  select(
    Plot_ID,
    Label
  ) %>%
  mutate(
    Label = case_when(
      Label %in% c("F_P", "F_C") ~ "F_CP",
      Label %in% c("A_P", "A_C") ~ "A_CP",
      Label %in% c("F_P_RegI", "F_C_RegI") ~ "F_RegI",
      Label %in% c("F_P_RegII", "F_C_RegII") ~ "F_RegII",
      TRUE ~ as.character(Label)
    )
  )


# Manual color mapping
color_mapping <- c(
  "A_CP" = "orange",
  "A_Old" = "sienna",
  "F_CP" = "yellow",
  "F_RegI" = "greenyellow",
  "F_RegII" = "chartreuse3",
  "F_Old" = "darkgreen"
)


# Assign colors to plot categories
categories_simplified$Color <- unname(
  color_mapping[categories_simplified$Label]
)

stopifnot(
  !anyDuplicated(categories_simplified$Plot_ID)
)


#-------------------------------------
## Prepare aligned NMDS coordinates ##
#-------------------------------------

nmds_plot_data <- nmds_selected %>%
  mutate(
    dominant_NMDS = recovery_score,
    
    secondary_NMDS = case_when(
      dominant_axis == "NMDS1" ~ NMDS2,
      dominant_axis == "NMDS2" ~ NMDS1
    )
  ) %>%
  left_join(
    categories_simplified,
    by = "Plot_ID"
  ) %>%
  select(
    configuration,
    Plot_ID,
    model,
    threshold,
    diversity,
    hill_order,
    dominant_axis,
    dominant_NMDS,
    secondary_NMDS,
    Label,
    Color
  )


#---------------------------
## Validate plotting data ##
#---------------------------

plot_check <- nmds_plot_data %>%
  group_by(configuration, model) %>%
  summarise(
    n_plots = n(),
    n_unique_plots = n_distinct(Plot_ID),
    .groups = "drop"
  )

print(plot_check)

stopifnot(
  nrow(nmds_plot_data) == 425,
  n_distinct(nmds_plot_data$configuration) == 5,
  all(plot_check$n_plots == 85),
  all(plot_check$n_unique_plots == 85),
  !anyNA(nmds_plot_data),
  all(is.finite(nmds_plot_data$dominant_NMDS)),
  all(is.finite(nmds_plot_data$secondary_NMDS))
)


# Inspect coordinate ranges
range(nmds_plot_data$dominant_NMDS)

range(nmds_plot_data$secondary_NMDS)


#----------------------
## Plotting settings ##
#----------------------

x_limits <- c(-0.60, 0.60)

y_limits <- c(-0.45, 0.45)


# Panel titles
title_mapping <- c(
  "Experts" = "Expert",
  "Perch" = "Perch",
  "BirdNET" = "BirdNET",
  "BirdNET-R" = "BirdNET-R",
  "RFCx" = "RFCx"
)


# Model order
model_order <- c(
  "Experts",
  "Perch",
  "BirdNET",
  "BirdNET-R",
  "RFCx"
)


#------------------------------
## Define plotting function ##
#------------------------------

plot_nmds <- function(dat, selected_model) {
  
  # Select configuration
  plot_data <- dat %>%
    filter(model == selected_model)
  
  stopifnot(
    nrow(plot_data) == 85,
    n_distinct(plot_data$configuration) == 1
  )
  
  
  # Extract aligned NMDS coordinates
  coords <- as.matrix(
    plot_data[, c("dominant_NMDS", "secondary_NMDS")]
  )
  
  rownames(coords) <- plot_data$Plot_ID
  
  
  # Set up NMDS plot
  plot(
    coords,
    type = "n",
    xlim = x_limits,
    ylim = y_limits,
    asp = 1,
    xlab = "",
    ylab = ""
  )
  
  
  # Calculate and draw group ellipses
  unique_groups <- unique(plot_data$Label)
  
  for (group in unique_groups) {
    
    group_coords <- coords[
      plot_data$Label == group,
      ,
      drop = FALSE
    ]
    
    
    # Calculate 95% dispersion ellipse
    ellipse_points <- vegan:::veganCovEllipse(
      cov(group_coords),
      center = colMeans(group_coords),
      scale = sqrt(qchisq(0.95, 2)),
      npoints = 100
    )
    
    
    # Draw transparent ellipse polygon
    polygon(
      ellipse_points,
      col = adjustcolor(
        color_mapping[group],
        alpha.f = 0.3
      ),
      border = NA
    )
    
    
    # Draw ellipse outline
    lines(
      ellipse_points,
      col = color_mapping[group],
      lwd = 2
    )
  }
  
  
  # Add individual plots
  points(
    coords,
    col = plot_data$Color,
    pch = 19,
    cex = 0.8
  )
  
  
  # Add panel title
  usr <- par("usr")
  
  text(
    x = usr[1] + 0.03,
    y = usr[4] - 0.03,
    labels = unname(title_mapping[selected_model]),
    adj = c(0, 1),
    cex = 1.0,
    font = 1
  )
}


#-------------------------
## Create plot layout ##
#-------------------------

png(
  filename = "Plots/nmds_td_05_q1.png",
  width = 170,
  height = 200,
  units = "mm",
  res = 1000
)


# Three rows and two columns:
# five NMDS panels and one shared legend
layout(
  matrix(
    c(
      1, 2,
      3, 4,
      5, 6
    ),
    ncol = 2,
    byrow = TRUE
  ),
  widths = c(1, 1),
  heights = c(1, 1, 1)
)


# Inner and outer margins

par(
  mar = c(1.5, 1.5, 1.5, 1.5),
  oma = c(4, 4, 2, 4),
  family = "sans"
)


#-----------------------------
## Plot NMDS configurations ##
#-----------------------------

for (selected_model in model_order) {
  
  plot_nmds(
    dat = nmds_plot_data,
    selected_model = selected_model
  )
}


#-------------------
## Shared legend ##
#-------------------

plot.new()

plot.window(
  xlim = c(0, 1),
  ylim = c(0, 1)
)

par(xpd = NA)


# Agricultural matrix
legend(
  x = 0.08,
  y = 0.90,
  legend = c(
    "Cacao/Pasture",
    "Oldgrowth"
  ),
  fill = unname(
    color_mapping[c(
      "A_CP",
      "A_Old"
    )]
  ),
  title = "Agricultural matrix",
  bty = "n",
  cex = 1.2,
  pt.cex = 1.4,
  title.adj = 0
)


# Forest matrix
legend(
  x = 0.08,
  y = 0.56,
  legend = c(
    "Cacao/Pasture",
    "Regeneration I",
    "Regeneration II",
    "Oldgrowth"
  ),
  fill = unname(
    color_mapping[c(
      "F_CP",
      "F_RegI",
      "F_RegII",
      "F_Old"
    )]
  ),
  title = "Forest matrix",
  bty = "n",
  cex = 1.2,
  pt.cex = 1.4,
  title.adj = 0
)


#------------------------
## Shared axis labels ##
#------------------------

# X-axis
mtext(
  "Dominant NMDS axis",
  side = 1,
  outer = TRUE,
  line = 1,
  cex = 1,
  adj = 0
)


# Y-axis
mtext(
  "Secondary NMDS axis",
  side = 2,
  outer = TRUE,
  line = 1,
  cex = 1,
  adj = 0
)


#------------------------
## Close plot device ##
#------------------------

dev.off()