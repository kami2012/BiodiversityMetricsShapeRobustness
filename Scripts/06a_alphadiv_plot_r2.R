rm(list = ls(all = TRUE))
Sys.setenv(LANG = "en")

library(scales)

## ============================================================================ ##
## Correspondence between expert-derived and automated alpha-diversity estimates
## ============================================================================ ##


#--------------
## Load data ##
#--------------

r2_results <- read.csv("Data/R2_alpha.csv", row.names = NULL, stringsAsFactors = FALSE)


#----------------------
## Plotting settings ##
#----------------------

full_names <- c(
  TD = "Taxonomic Alpha Diversity",
  FD = "Functional Alpha Diversity",
  PD = "Phylogenetic Alpha Diversity"
)

diversity_order <- c("TD", "FD", "PD")

model_cols <- c(
  BirdNET = "#1f78b4",
  BirdNET_retrained = "#6a3d9a",
  RFC = "#33a02c",
  Perch = "#e66101"
)

# Point shapes represent Hill-number order
q_shapes <- c(
  "0" = 1,
  "1" = 10,
  "2" = 16
)

# Four classifiers × two thresholds
x_positions <- 1:8

threshold_labels <- rep(
  c("0.5", "0.9"),
  times = 4
)

model_positions <- c(
  1.5,
  3.5,
  5.5,
  7.5
)

model_labels <- c(
  "BirdNET",
  "BirdNET-R",
  "RFCx",
  "Perch"
)

position_lookup <- c(
  "BirdNET_0.5" = 1,
  "BirdNET_0.9" = 2,
  "BirdNET_retrained_0.5" = 3,
  "BirdNET_retrained_0.9" = 4,
  "RFC_0.5" = 5,
  "RFC_0.9" = 6,
  "Perch_0.5" = 7,
  "Perch_0.9" = 8
)


#----------------
## Open device ##
#----------------

png(
  filename = "Plots/r2_alpha.png",
  width = 235,
  height = 140,
  units = "mm",
  res = 1000
)

# Outer margin:
# bottom, left, top, right
par(
  oma = c(0, 2.7, 0, 0),
  family = "sans"
)

# Row 1: three panels
# Row 2: blank spacer
# Row 3: shared legend
layout(
  mat = matrix(
    c(
      1, 2, 3,
      4, 4, 4,
      5, 5, 5
    ),
    nrow = 3,
    byrow = TRUE
  ),
  heights = c(1, 0.07, 0.12)
)


#----------------
## Plot panels ##
#----------------

for (panel_index in seq_along(diversity_order)) {
  
  div <- diversity_order[panel_index]
  
  subset_data <- r2_results[
    r2_results$Diversity == div,
    ,
    drop = FALSE
  ]
  
  # Identical margins for all panels
  par(
    mar = c(6.3, 2.2, 1.7, 0.8),
    family = "sans"
  )
  
  plot(
    NA,
    xlim = c(0.5, 8.5),
    ylim = c(-0.015, 0.415),
    xaxt = "n",
    yaxt = "n",
    xlab = "",
    ylab = "",
    main = "",
    bty = "l"
  )
  
  # Panel title, positioned close to plot
  mtext(
    text = full_names[div],
    side = 3,
    line = 0,
    cex = 1.25,
    font = 1
  )
  
  # Horizontal reference lines
  abline(
    h = seq(0, 0.4, by = 0.1),
    col = alpha("black", 0.25),
    lty = 3,
    lwd = 0.8
  )
  
  # Vertical separators between classifier groups
  abline(
    v = c(2.5, 4.5, 6.5),
    col = alpha("black", 0.18),
    lty = 3,
    lwd = 0.8
  )
  
  # Y-axis labels only on first panel
  if (panel_index == 1) {
    
    axis(
      side = 2,
      at = seq(0, 0.4, by = 0.1),
      labels = sprintf(
        "%.1f",
        seq(0, 0.4, by = 0.1)
      ),
      las = 1,
      cex.axis = 0.9,
      mgp = c(3, 0.55, 0)
    )
  }
  
  # Threshold labels
  axis(
    side = 1,
    at = x_positions,
    labels = threshold_labels,
    tick = TRUE,
    line = 0,
    cex.axis = 0.95,
    mgp = c(3, 0.45, 0)
  )
  
  # Invisible axis positions for classifier groups
  axis(
    side = 1,
    at = model_positions,
    labels = FALSE,
    tick = FALSE
  )
  
  # Rotated classifier labels
  text(
    x = model_positions,
    y = par("usr")[3] - 0.045,
    labels = model_labels,
    srt = 30,
    adj = c(0.85, 1),
    xpd = TRUE,
    cex = 1.2,
    font = 1
  )
  
  
  #-------------------------
  ## Plot available values ##
  #-------------------------
  
  if (nrow(subset_data) > 0) {
    
    for (i in seq_len(nrow(subset_data))) {
      
      current_row <- subset_data[i, ]
      
      threshold_value <- as.character(
        current_row$Threshold
      )
      
      q_value <- as.character(
        current_row$q
      )
      
      model_value <- as.character(
        current_row$Model
      )
      
      position_key <- paste(
        model_value,
        threshold_value,
        sep = "_"
      )
      
      x_pos <- unname(
        position_lookup[position_key]
      )
      
      point_col <- unname(
        model_cols[model_value]
      )
      
      point_shape <- unname(
        q_shapes[q_value]
      )
      
      if (
        is.na(x_pos) ||
        is.na(point_col) ||
        is.na(point_shape) ||
        is.na(current_row$R2)
      ) {
        next
      }
      
      points(
        x = x_pos,
        y = current_row$R2,
        pch = point_shape,
        col = point_col,
        cex = 2.0,
        lwd = 1.3
      )
    }
  }
  
  
  #-------------------------------------
  ## Perch 0.9 graphical placeholder ##
  #-------------------------------------
  
  text(
    x = unname(
      position_lookup["Perch_0.9"]
    ),
    y = 0.20,
    labels = "No estimate",
    col = unname(
      model_cols["Perch"]
    ),
    srt = 90,
    cex = 1.3,
    font = 1
  )
}


#------------------------------------
## Empty spacer above the legend ##
#------------------------------------

par(
  mar = c(0, 0, 0, 0),
  family = "sans"
)

plot.new()


#-----------------
## Shared legend ##
#-----------------

par(
  mar = c(0, 0, 0, 0),
  family = "sans"
)

plot.new()

legend(
  x = "center",
  legend = c(
    expression(q == 0),
    expression(q == 1),
    expression(q == 2)
  ),
  pch = unname(q_shapes),
  horiz = TRUE,
  bty = "n",
  pt.cex = 1.5,
  cex = 1.3,
  title = "Hill numbers",
  xpd = NA
)


#--------------------------------
## Shared y-axis label outside ##
#--------------------------------

mtext(
  expression(R^2),
  side = 2,
  outer = TRUE,
  line = 0.7,
  at = 0.64,
  cex = 1.15
)

dev.off()