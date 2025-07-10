rm(list=ls(all=TRUE))
Sys.setenv(LANG = "en")

# Working directory
setwd("E:/Manuscripts/2_KI_ecuador")

library(scales)

## ============================================================================ ##
## Compare and plot R^2 (correlation between expert annotations and AI detections)


#--------------
## Load data ##
#--------------

r2_results <- read.csv("Data/R2_alpha.csv", row.names = NULL)

full_names <- c(
  TD = "Taxonomic Alpha Diversity",
  PD = "Phylogenetic Alpha Diversity",
  FD = "Functional Alpha Diversity"
)

# Fill colors for models
model_cols <- c(
  "BirdNET" = "#1f78b4",
  "BirdNET_retrained" = "#6a3d9a",
  "RFC" = "#33a02c"
)


# Open plotting device
png("Plots/r2_alpha.png", width = 230, height = 150, units = "mm", res = 1000)

# Set layout and margins
par(mfrow = c(1, 3), 
    mar = c(16, 2.5, 2, 1), # inner margins: bottom, left, top, right
    oma = c(1, 5, 2, 0))  # oma = outer margins

# Shapes
threshold05_shapes <- c("0" = 1, "1" = 10, "2" = 16)  # circle, triangle, filled circle
threshold09_shapes <- c("0" = 0, "1" = 7, "2" = 15)  # circle, triangle, filled rectangular

x_labels <- c("BirdNET_0.5 (334 birds)", "BirdNET_0.9 (240 birds)", 
              "BirdNET_retrained_0.5 (138 birds)", "BirdNET_retrained_0.9 (127 birds)", 
              "RFCx_0.5 (75 birds)", "RFCx_0.9 (75 birds)")
x_positions <- 1:6

for (div in c("TD", "FD", "PD")) {
  
  subset_data <- r2_results[r2_results$Diversity == div, ]
  
  plot(NA, xlim = c(0.5, 6.5), ylim = c(0, 0.4), 
       xaxt = "n", yaxt = ifelse(div == "TD", "s", "n"),
       xlab = "", ylab = "", main = full_names[div], cex.main = 1.5)
  
  abline(h = c(0, 0.1, 0.2, 0.3, 0.4), col = alpha("black", 0.5), lty=3, lwd=1)
  
  #axis(1, at = x_positions, labels = x_labels, las = 2)
  # Suppress default x-axis labels
  axis(1, at = x_positions, labels = FALSE)
  
  # Add rotated labels
  text(x = x_positions, y = par("usr")[3] - 0.03,  # Adjust y as needed for your plot
       labels = x_labels, srt = 69, adj = 1, xpd = TRUE, cex = 1.2)
  
  
  if (div == "TD") axis(2)
  
  for (i in 1:nrow(subset_data)) {
    row <- subset_data[i, ]
    model_index <- match(row$Model, c("BirdNET", "BirdNET_retrained", "RFC"))
    threshold_index <- match(as.character(row$Threshold), c("0.5", "0.9"))
    x_pos <- (model_index - 1) * 2 + threshold_index
    fill_col <- model_cols[row$Model]
    if (as.character(row$Threshold) == "0.5") {
      shape <- threshold05_shapes[as.character(row$q)]
    } else {
      shape <- threshold09_shapes[as.character(row$q)]
    }
    points(x = x_pos, y = row$R2, col = fill_col, pch = shape, cex = 2.0)
  }
  
  if (div == "TD") {
    legend(x = 0.26, y= 0.42, 
           legend = c("Threshold 0.5:", "q = 0", "q = 1", "q = 2", 
                      "",  # spacer
                      "Threshold 0.9:", "q = 0", "q = 1", "q = 2"),
           pch = c(NA, threshold05_shapes, NA, NA, threshold09_shapes), 
           bty = "o", 
           pt.cex = 1.3, # point size in legend
           cex = 1.3,    # text size in legend
           text.font = c(2, 1, 1, 1, 1, 2, 1, 1, 1), # Bold for titles, normal for others
           bg = "white")  
  }
}

# Global axis labels (only once)
mtext(expression(R^2), side = 2, outer = TRUE, line = 2.5, cex = 1.2)

dev.off()


