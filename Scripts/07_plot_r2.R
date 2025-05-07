rm(list=ls(all=TRUE))
Sys.setenv(LANG = "en")

# Working directory
setwd("E:/Manuscripts/2_KI_ecuador")

## ============================================================================ ##
## Compare and plot R^2 (correlation between expert annotations and AI detections)


#--------------
## Load data ##
#--------------

r2_results <- read.csv("Data/R2.csv", row.names = NULL)

full_names <- c(
  TD = "Taxonomic Diversity",
  PD = "Phylogenetic Diversity",
  FD = "Functional Diversity"
)

# Fill colors for models
model_cols <- c(
  "BirdNET" = "#1f78b4",
  "BirdNET_retrained" = "#6a3d9a",
  "RFC" = "#33a02c"
)


# Open plotting device
png("Plots/r2.png", width = 230, height = 160, units = "mm", res = 1000)

# Set layout and margins
par(mfrow = c(1, 3), 
    mar = c(1, 1, 2, 1), # inner margins: bottom, left, top, right
    oma = c(4, 5, 4, 0))  # oma = outer margins

# Colors
threshold_cols <- c("0.5" = "black", "0.9" = adjustcolor("black", alpha.f = 0.5))

# Shapes
q_shapes <- c("0" = 1, "1" = 10, "2" = 16)  # circle, triangle, filled circle

# Loop through diversity types
for (div in unique(r2_results$Diversity)) {
  
  subset_data <- r2_results[r2_results$Diversity == div, ]
  
  plot(NA, xlim = c(0.5, 3.5), ylim = c(0, 1), 
       xaxt = "n", yaxt = ifelse(div == "TD", "s", "n"),  # only left panel shows y-axis
       xlab = "", ylab = "", main = full_names[div], cex.main = 1.5)
  
  axis(1, at = 1:3, labels = c("BirdNET", "BirdNET_retrained", "RFC"))
  
  if (div == "TD") axis(2)  # show y-axis only for the first plot
  
  # Plot points (your existing plotting logic here...)
  for (i in 1:nrow(subset_data)) {
    row <- subset_data[i, ]
    x_pos <- ifelse(row$model == "BirdNET", 1,
                    ifelse(row$model == "BirdNET_retrained", 2, 3))
    threshold <- as.character(row$Threshold)
    fill_col <- model_cols[row$model]
    if (threshold == "0.9") {
      fill_col <- adjustcolor(fill_col, alpha.f = 0.5)
    }
    shape <- q_shapes[as.character(row$q)]
    points(x = x_pos, y = row$R2, col = fill_col, pch = shape, cex = 2.0)
  }
  
  # Add legend in only one panel (e.g. FD)
  if (div == "FD") {
    legend("bottomleft", 
           legend = c("q = 0", "q = 1", "q = 2"),
           pch = c(1, 10, 16), bty = "n", pt.cex = 1)
    legend("topleft", 
           legend = c("Threshold 0.5", "Threshold 0.9"),
           col = threshold_cols, 
           pch = 16, bty = "n", pt.cex = 1)
  }
}

# Global axis labels (only once)
mtext(expression(R^2), side = 2, outer = TRUE, line = 2.5, cex = 1.2)
mtext("Model", side = 1, outer = TRUE, line = 2.5, cex = 1.2)

dev.off()
