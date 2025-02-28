rm(list=ls(all=TRUE))
Sys.setenv(LANG = "en")

## ============================================================================================================ ##
## Test Correlation of Alpha-Diversity (TD, PD, FD; q = (0, 1, 2)) between expert annotations and AI detections


#--------------
## Load data ##
#--------------

## Taxonomic Diversity

# experts
experts_TD <- get(load("Data/1_experts/alphadiv/TD_est_inci.rda"))

# rfc
rfc_TD_05 <- get(load("Data/2_rainforest_connection/Threshold_0.5/alphadiv/TD_est_inci.rda"))
rfc_TD_09 <- get(load("Data/2_rainforest_connection/Threshold_0.9/alphadiv/TD_est_inci.rda"))

# birdNET
birdNET_TD_05 <- get(load("Data/3_birdNET/Threshold_0.5/alphadiv/TD_est_inci.rda"))
birdNET_TD_09 <- get(load("Data/3_birdNET/Threshold_0.9/alphadiv/TD_est_inci.rda"))


#---------------------------------
## Make a comprehensive dataset ##
#---------------------------------

## Taxonomic Diversity

# Select only relevant columns and rename qTD appropriately
experts_TD <- experts_TD %>% select(Assemblage, Order.q, qTD) %>% rename(expert_qTD = qTD)
rfc_TD_05 <- rfc_TD_05 %>% select(Assemblage, Order.q, qTD) %>% rename(rfc_05_qTD = qTD)
rfc_TD_09 <- rfc_TD_09 %>% select(Assemblage, Order.q, qTD) %>% rename(rfc_09_qTD = qTD)
birdNET_TD_05 <- birdNET_TD_05 %>% select(Assemblage, Order.q, qTD) %>% rename(birdNET_05_qTD = qTD)
birdNET_TD_09 <- birdNET_TD_09 %>% select(Assemblage, Order.q, qTD) %>% rename(birdNET_09_qTD = qTD)

# List of dataframes to merge
df_list <- list(experts_TD, rfc_TD_05, rfc_TD_09, birdNET_TD_05, birdNET_TD_09)

# Merge all dataframes by "Assemblage" and "Order.q"
alphadiv_TD <- Reduce(function(x, y) merge(x, y, by = c("Assemblage", "Order.q"), all = TRUE), df_list)


#-------------------------
## Plot Alpha-Diversity TD
#-------------------------


layout(matrix(c(1, 2, 
                3, 4, 
                5, 6), 
              ncol = 2, 
              byrow = TRUE), 
       widths = c(1, 1), 
       heights = c(1, 1, 1))

par(mar = c(4, 4, 1, 1), oma = c(2, 5, 3, 2)) # bottom, left, top, right

# Define colors for consistency
birdnet_col <- "blue"
rfc_col <- "red"

# Define q orders
q_orders <- c(0, 1, 2)

# Loop through q orders and create the plots
for (q in q_orders) {
  df_subset <- alphadiv_TD %>% filter(Order.q == q)
  
  # Experts vs. BirdNET (09)
  lm_birdnet <- lm(df_subset[["expert_qTD"]] ~ df_subset[["birdNET_09_qTD"]])
  r2_birdnet <- summary(lm_birdnet)$r.squared
  
  plot(df_subset[["birdNET_09_qTD"]], df_subset[["expert_qTD"]], 
       xlab = "birdNET [239 species]", 
       ylab = "experts [334 species]", 
       pch = 16)
  abline(lm_birdnet, col = birdnet_col, lwd = 2)
  
  # Add R² to the plot
  text(x = max(df_subset[["birdNET_09_qTD"]]) * 0.8, 
       y = max(df_subset[["expert_qTD"]]) * 0.9, 
       labels = paste("R² =", round(r2_birdnet, 2)), col = birdnet_col, cex = 1.2)
  
  # Experts vs. RFC (09)
  lm_rfc <- lm(df_subset[["expert_qTD"]] ~ df_subset[["rfc_09_qTD"]])
  r2_rfc <- summary(lm_rfc)$r.squared
  
  plot(df_subset[["rfc_09_qTD"]], df_subset[["expert_qTD"]], 
       xlab = "RFC [75 species]",
       ylab = "experts [334 species]", 
       pch = 16)
  abline(lm_rfc, col = rfc_col, lwd = 2)
  
  # Add R² to the plot
  text(x = max(df_subset[["rfc_09_qTD"]]) * 0.8, 
       y = max(df_subset[["expert_qTD"]]) * 0.9, 
       labels = paste("R² =", round(r2_rfc, 2)), col = rfc_col, cex = 1.2)
}

# Add column labels
mtext("birdNET", side = 3, line = 1, outer = TRUE, at = 0.25, cex = 1.2, font = 2)
mtext("RFC", side = 3, line = 1, outer = TRUE, at = 0.75, cex = 1.2, font = 2)

# Add row labels (q values)
mtext("q = 0", side = 2, line = 2.5, outer = TRUE, at = 0.85, cex = 1.2, font = 2)
mtext("q = 1", side = 2, line = 2.5, outer = TRUE, at = 0.50, cex = 1.2, font = 2)
mtext("q = 2", side = 2, line = 2.5, outer = TRUE, at = 0.15, cex = 1.2, font = 2)

# Reset plotting layout to default
par(mfrow = c(1, 1))





























