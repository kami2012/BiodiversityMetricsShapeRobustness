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

# Save the plot as a PDF
png("Plots/betadiv/TD_Threshold0.5.png", width = 170, height = 200, units = "mm", res = 1000)


layout(matrix(c(1, 2, 
                3, 4, 
                5, 6), 
              ncol = 2, 
              byrow = TRUE), 
       widths = c(1, 1), 
       heights = c(1, 1, 1))

par(mar = c(2, 1.5, 0.5, 1), oma = c(4, 4, 4, 4)) # bottom, left, top, right
par(bg = "white")

# Define colors for consistency
birdnet_col <- "darkblue"
rfc_col <- "forestgreen"


# Loop through q orders and create the plots
for (i in 2:4) {  # Loop through columns 2 to 4
  
  # Experts vs. BirdNET (Threshold 0.5)
  lm_birdnet <- lm(experts_nmds1[[i]] ~ birdNET_05_nmds1[[i]])
  r2_birdnet <- summary(lm_birdnet)$r.squared
  
  plot(birdNET_05_nmds1[[i]], experts_nmds1[[i]], 
       #xlab = "Community [birdNET 0.5, 333 birds]", 
       #ylab = "Community [experts, 334 birds]", 
       pch = 1)
  
  # Calculate the x-range for the current data
  x_range <- range(birdNET_05_nmds1[[i]], na.rm = TRUE)
  # Compute the predicted y-values for these endpoints using the model coefficients
  y_pred <- coef(lm_birdnet)[1] + coef(lm_birdnet)[2] * x_range
  # Draw the line segment
  lines(x_range, y_pred, col = birdnet_col, lwd = 2)
  
  #abline(lm_birdnet, col = birdnet_col, lwd = 2)
  
  # Add R² to the plot
  text(x = max(birdNET_05_nmds1[[i]]) * 0.6, 
       y = min(experts_nmds1[[i]]) * 0.8, 
       labels = paste("R² =", round(r2_birdnet, 2)), 
       col = birdnet_col, 
       cex = 1.5)
  
  # Experts vs. RFC (Threshold 0.5)
  lm_rfc <- lm(experts_nmds1[[i]] ~ rfc_05_nmds1[[i]])
  r2_rfc <- summary(lm_rfc)$r.squared
  
  plot(rfc_05_nmds1[[i]], experts_nmds1[[i]], 
       #xlab = "Community [RFC 0.5, 75 birds]",
       #ylab = "Community [experts, 334 birds]", 
       pch = 1)
  
  #abline(lm_rfc, col = rfc_col, lwd = 2)
  
  # Calculate the x-range for the current data
  x_range <- range(rfc_05_nmds1[[i]], na.rm = TRUE)
  # Compute the predicted y-values for these endpoints using the model coefficients
  y_pred <- coef(lm_rfc)[1] + coef(lm_rfc)[2] * x_range
  # Draw the line segment
  lines(x_range, y_pred, col = rfc_col, lwd = 2)
  
  # Add R² to the plot
  text(x = min(rfc_05_nmds1[[i]], na.rm = TRUE) * 0.6, 
       y = min(experts_nmds1[[i]], na.rm = TRUE) * 0.8, 
       labels = paste("R² =", round(r2_rfc, 2)), 
       col = rfc_col, 
       cex = 1.5)
}
# top
mtext("Taxonomic Beta Diversity", side = 3, line = 1, outer = TRUE, at = 0.50, cex = 1.4, font = 2)

# left
mtext("Community [birdNET (T0.5), 333 birds]", side = 1, line = 2, outer = TRUE, at = 0.25, cex = 1, font = 1)
mtext("Community [RFC (T0.5), 75 birds]", side = 1, line = 2, outer = TRUE, at = 0.75, cex = 1, font = 1)

# bottom 
mtext("Community [experts, 334 birds]", side = 2, line = 2, outer = TRUE, at = 0.50, cex = 1, font = 1)

# right 
mtext("q = 0", side = 4, line = 1, outer = TRUE, at = 0.83, cex = 1.4, font = 2)
mtext("q = 1", side = 4, line = 1, outer = TRUE, at = 0.5, cex = 1.4, font = 2)
mtext("q = 2", side = 4, line = 1, outer = TRUE, at = 0.17, cex = 1.4, font = 2)

dev.off()



























