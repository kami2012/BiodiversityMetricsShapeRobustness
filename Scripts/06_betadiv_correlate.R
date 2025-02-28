rm(list=ls(all=TRUE))
Sys.setenv(LANG = "en")

## ============================================================================================================ ##
## Test Correlation of Beta-Diversity (TD, PD, FD; q = (0, 1, 2)) between expert annotations and AI detections


#--------------
## Load data ##
#--------------

# experts
experts_nmds1 <- read.csv("Data/1_experts/betadiv/nmds_axis1.csv", row.names = NULL)

# rfc
rfc_05_nmds1 <- read.csv("Data/2_rainforest_connection/Threshold_0.5/betadiv/nmds_axis1.csv")
#rfc_09_nmds1 <- read.csv("Data/2_rainforest_connection/Threshold_0.9/betadiv/nmds_axis1.csv")

# birdNET
birdNET_05_nmds1 <- read.csv("Data/3_birdNET/Threshold_0.5/betadiv/nmds_axis1.csv")
#birdNET_09_nmds1 <- read.csv("Data/3_birdNET/Threshold_0.9/betadiv/nmds_axis1.csv")



#--------------------------
## Plot Beta Diversity (TD)
#--------------------------


layout(matrix(c(1, 2, 
                3, 4, 
                5, 6), 
              ncol = 2, 
              byrow = TRUE), 
       widths = c(1, 1), 
       heights = c(1, 1, 1))

par(mar = c(4, 4, 1, 1), oma = c(2, 5, 3, 2)) # bottom, left, top, right

# Define colors for consistency
birdnet_col <- "#2980b9"
rfc_col <- "#01805a"


# Loop through q orders and create the plots
for (i in 2:4) {  # Loop through columns 2 to 4
  
  # Experts vs. BirdNET (Threshold 0.5)
  lm_birdnet <- lm(experts_nmds1[[i]] ~ birdNET_05_nmds1[[i]])
  r2_birdnet <- summary(lm_birdnet)$r.squared
  
  plot(birdNET_05_nmds1[[i]], experts_nmds1[[i]], 
       xlab = "Community [birdNET 0.5, 333 birds]", 
       ylab = "Community [experts, 334 birds]", 
       pch = 1)
  abline(lm_birdnet, col = birdnet_col, lwd = 2)
  
  # Add R² to the plot
  text(x = max(birdNET_05_nmds1[[i]]) * 0.8, 
       y = min(experts_nmds1[[i]]) * 0.8, 
       labels = paste("R² =", round(r2_birdnet, 2)), col = birdnet_col, cex = 1.2)
  
  # Experts vs. RFC (Threshold 0.5)
  lm_rfc <- lm(experts_nmds1[[i]] ~ rfc_05_nmds1[[i]])
  r2_rfc <- summary(lm_rfc)$r.squared
  
  plot(rfc_05_nmds1[[i]], experts_nmds1[[i]], 
       xlab = "Community [RFC 0.5, 75 birds]",
       ylab = "Community [experts, 334 birds]", 
       pch = 1)
  abline(lm_rfc, col = rfc_col, lwd = 2)
  
  # Add R² to the plot
  text(x = min(rfc_05_nmds1[[i]], na.rm = TRUE) * 0.8, 
       y = min(experts_nmds1[[i]], na.rm = TRUE) * 0.8, 
       labels = paste("R² =", round(r2_rfc, 2)), 
       col = rfc_col, 
       cex = 1.2)
}

# Add column labels
mtext("birdNET V2.4", side = 3, line = 1, outer = TRUE, at = 0.25, cex = 1.2, font = 2)
mtext("Rainforest connection", side = 3, line = 1, outer = TRUE, at = 0.75, cex = 1.2, font = 2)

# Add row labels (q values)
mtext("TD, q = 0", side = 2, line = 2.5, outer = TRUE, at = 0.85, cex = 1.2, font = 2)
mtext("TD, q = 1", side = 2, line = 2.5, outer = TRUE, at = 0.50, cex = 1.2, font = 2)
mtext("TD, q = 2", side = 2, line = 2.5, outer = TRUE, at = 0.15, cex = 1.2, font = 2)






























