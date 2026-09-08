rm(list=ls(all=TRUE))
Sys.setenv(LANG = "en")

library(dplyr)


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

# birdNET_retrained
birdNETRe_TD_05 <- get(load("Data/4_birdNET_retrained/Threshold_0.5/alphadiv/TD_est_inci.rda"))
birdNETRe_TD_09 <- get(load("Data/4_birdNET_retrained/Threshold_0.9/alphadiv/TD_est_inci.rda"))

# perch
perch_TD_05 <- get(load("Data/5_perch/Threshold_0.5/alphadiv/TD_est_inci.rda"))


## Phylogenetic Diversity

# experts
experts_PD <- get(load("Data/1_experts/alphadiv/PD_est_inci.rda"))

# rfc
rfc_PD_05 <- get(load("Data/2_rainforest_connection/Threshold_0.5/alphadiv/PD_est_inci.rda"))
rfc_PD_09 <- get(load("Data/2_rainforest_connection/Threshold_0.9/alphadiv/PD_est_inci.rda"))

# birdNET
birdNET_PD_05 <- get(load("Data/3_birdNET/Threshold_0.5/alphadiv/PD_est_inci.rda"))
birdNET_PD_09 <- get(load("Data/3_birdNET/Threshold_0.9/alphadiv/PD_est_inci.rda"))

# birdNET_retrained
birdNETRe_PD_05 <- get(load("Data/4_birdNET_retrained/Threshold_0.5/alphadiv/PD_est_inci.rda"))
birdNETRe_PD_09 <- get(load("Data/4_birdNET_retrained/Threshold_0.9/alphadiv/PD_est_inci.rda"))

# perch
perch_PD_05 <- get(load("Data/5_perch/Threshold_0.5/alphadiv/PD_est_inci.rda"))


## Functional Diversity

# experts
experts_FD <- get(load("Data/1_experts/alphadiv/FD_est_inci.rda"))

# rfc
rfc_FD_05 <- get(load("Data/2_rainforest_connection/Threshold_0.5/alphadiv/FD_est_inci.rda"))
rfc_FD_09 <- get(load("Data/2_rainforest_connection/Threshold_0.9/alphadiv/FD_est_inci.rda"))

# birdNET
birdNET_FD_05 <- get(load("Data/3_birdNET/Threshold_0.5/alphadiv/FD_est_inci.rda"))
birdNET_FD_09 <- get(load("Data/3_birdNET/Threshold_0.9/alphadiv/FD_est_inci.rda"))

# birdNET_retrained
birdNETRe_FD_05 <- get(load("Data/4_birdNET_retrained/Threshold_0.5/alphadiv/FD_est_inci.rda"))
birdNETRe_FD_09 <- get(load("Data/4_birdNET_retrained/Threshold_0.9/alphadiv/FD_est_inci.rda"))

# perch
perch_FD_05 <- get(load("Data/5_perch/Threshold_0.5/alphadiv/FD_est_inci.rda"))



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
birdNETRe_TD_05 <- birdNETRe_TD_05 %>% select(Assemblage, Order.q, qTD) %>% rename(birdNETRe_05_qTD = qTD)
birdNETRe_TD_09 <- birdNETRe_TD_09 %>% select(Assemblage, Order.q, qTD) %>% rename(birdNETRe_09_qTD = qTD)
perch_TD_05 <- perch_TD_05 %>% select(Assemblage, Order.q, qTD) %>% rename(perch_05_qTD = qTD)

## Phylogenetic Diversity

# Select only relevant columns and rename qTD appropriately
experts_PD <- experts_PD %>% select(Assemblage, Order.q, qPD) %>% rename(expert_qPD = qPD)
rfc_PD_05 <- rfc_PD_05 %>% select(Assemblage, Order.q, qPD) %>% rename(rfc_05_qPD = qPD)
rfc_PD_09 <- rfc_PD_09 %>% select(Assemblage, Order.q, qPD) %>% rename(rfc_09_qPD = qPD)
birdNET_PD_05 <- birdNET_PD_05 %>% select(Assemblage, Order.q, qPD) %>% rename(birdNET_05_qPD = qPD)
birdNET_PD_09 <- birdNET_PD_09 %>% select(Assemblage, Order.q, qPD) %>% rename(birdNET_09_qPD = qPD)
birdNETRe_PD_05 <- birdNETRe_PD_05 %>% select(Assemblage, Order.q, qPD) %>% rename(birdNETRe_05_qPD = qPD)
birdNETRe_PD_09 <- birdNETRe_PD_09 %>% select(Assemblage, Order.q, qPD) %>% rename(birdNETRe_09_qPD = qPD)
perch_PD_05 <- perch_PD_05 %>% select(Assemblage, Order.q, qPD) %>% rename(perch_05_qPD = qPD)

## Functional Diversity

# Select only relevant columns and rename qTD appropriately
experts_FD <- experts_FD %>% select(Assemblage, Order.q, qFD) %>% rename(expert_qFD = qFD)
rfc_FD_05 <- rfc_FD_05 %>% select(Assemblage, Order.q, qFD) %>% rename(rfc_05_qFD = qFD)
rfc_FD_09 <- rfc_FD_09 %>% select(Assemblage, Order.q, qFD) %>% rename(rfc_09_qFD = qFD)
birdNET_FD_05 <- birdNET_FD_05 %>% select(Assemblage, Order.q, qFD) %>% rename(birdNET_05_qFD = qFD)
birdNET_FD_09 <- birdNET_FD_09 %>% select(Assemblage, Order.q, qFD) %>% rename(birdNET_09_qFD = qFD)
birdNETRe_FD_05 <- birdNETRe_FD_05 %>% select(Assemblage, Order.q, qFD) %>% rename(birdNETRe_05_qFD = qFD)
birdNETRe_FD_09 <- birdNETRe_FD_09 %>% select(Assemblage, Order.q, qFD) %>% rename(birdNETRe_09_qFD = qFD)
perch_FD_05 <- perch_FD_05 %>% select(Assemblage, Order.q, qFD) %>% rename(perch_05_qFD = qFD)

## Threshold 0.5 and Threshold 0.9
# List of dataframes to merge
lst_alphadiv <- list(experts_TD, rfc_TD_05, rfc_TD_09, birdNET_TD_05, birdNET_TD_09, birdNETRe_TD_05, birdNETRe_TD_09, perch_TD_05,
                     experts_PD, rfc_PD_05, rfc_PD_09, birdNET_PD_05, birdNET_PD_09, birdNETRe_PD_05, birdNETRe_PD_09, perch_PD_05,
                     experts_FD, rfc_FD_05, rfc_FD_09, birdNET_FD_05, birdNET_FD_09, birdNETRe_FD_05, birdNETRe_FD_09, perch_FD_05)

# Merge all dataframes by "Assemblage" and "Order.q"
alphadiv <- Reduce(function(x, y) merge(x, y, by = c("Assemblage", "Order.q"), all = TRUE), lst_alphadiv)


## Threshold 0.5
# List of dataframes to merge
lst_alphadiv_05 <- list(experts_TD, rfc_TD_05, birdNET_TD_05, birdNETRe_TD_05, perch_TD_05,
                        experts_PD, rfc_PD_05, birdNET_PD_05, birdNETRe_PD_05, perch_PD_05,
                        experts_FD, rfc_FD_05, birdNET_FD_05, birdNETRe_FD_05, perch_FD_05)

# Merge all dataframes by "Assemblage" and "Order.q"
alphadiv_05 <- Reduce(function(x, y) merge(x, y, by = c("Assemblage", "Order.q"), all = TRUE), lst_alphadiv_05)


## Threshold 0.9
# List of dataframes to merge
lst_alphadiv_09 <- list(experts_TD, rfc_TD_09, birdNET_TD_09, birdNETRe_TD_09, 
                        experts_PD, rfc_PD_09, birdNET_PD_09, birdNETRe_PD_09, 
                        experts_FD, rfc_FD_09, birdNET_FD_09, birdNETRe_FD_09)

# Merge all dataframes by "Assemblage" and "Order.q"
alphadiv_09 <- Reduce(function(x, y) merge(x, y, by = c("Assemblage", "Order.q"), all = TRUE), lst_alphadiv_09)


write.csv(alphadiv, "Data/alphadiv.csv", row.names = FALSE)

#-------------------------------------
## Plot Alpha-Diversity (Treshold 0.5)
#-------------------------------------

# Save R^2
r2_results <- data.frame(Model = character(),
                         Threshold = numeric(),
                         Diversity = character(),
                         q = numeric(),
                         R2 = numeric(),
                         stringsAsFactors = FALSE)

divTypes <- c("TD", "PD", "FD") 
titles <- c("Taxonomic Alpha Diversity (Threshold 0.5)", "Phylogenetic Alpha Diversity (Threshold 0.5)", "Functional Alpha Diversity (Threshold 0.5)") 

for (i in seq_along(divTypes)) {
  col_range <- c(1:2, (3:7) + (i - 1) * 5) 
  df_subset_div <- alphadiv_05[, col_range]  # Extract columns
  
  # Correctly format the file name using paste0()
  png_filename <- paste0("Plots/alphadiv/", divTypes[i], "_Threshold0.5.png")
  png(
    png_filename,
    width = 220,
    height = 200,
    units = "mm",
    res = 1000
  )

  # Layout for 3 plots
  layout(
    matrix(1:12, nrow = 3, ncol = 4, byrow = TRUE),
    widths = rep(1, 4),
    heights = rep(1, 3)
  )
  
  par(mar = c(2, 2, 1, 1),    # inner margins: bottom, left, top, right
      oma = c(5, 5, 3, 3))    # outer margins for shared axes and title
  par(bg = "white")
  
  
  # Define colors for consistency
  birdnet_col <- "#1f78b4"
  birdnetRe_col <- "#6a3d9a"
  rfc_col <- "#33a02c"
  perch_col <- "#e66101"

  # Define q orders
  q_orders <- c(0, 1, 2)

  # Loop through q orders and create the plots
  for (q in q_orders) {
    df_subset_div_q <- df_subset_div %>% filter(Order.q == q)
  
    # Experts vs. BirdNET 
    lm_birdnet <- lm(df_subset_div_q[[3]] ~ df_subset_div_q[[5]])
    r2_birdnet <- summary(lm_birdnet)$r.squared
    
    r2_results <- rbind(r2_results, data.frame(
      Model = "BirdNET",
      Threshold = 0.5,
      Diversity = divTypes[i],
      q = q,  
      R2 = r2_birdnet
    ))
  
    plot(df_subset_div_q[[5]], df_subset_div_q[[3]], 
        pch = 1,
        col = adjustcolor(birdnet_col, alpha.f = 0.4))
    abline(lm_birdnet, col = birdnet_col, lwd = 2)
  
    # Add R² to the plot
    usr_coords <- par("usr") 
    text(x = usr_coords[1] + (usr_coords[2] - usr_coords[1]) * 0.22, 
         y = usr_coords[4] - (usr_coords[4] - usr_coords[3]) * 0.1,  
         labels = paste("R² =", round(r2_birdnet, 2)), 
         col = birdnet_col, 
         cex = 1.2)  
    
    # Experts vs. BirdNET_retrained 
    lm_birdnetRe <- lm(df_subset_div_q[[3]] ~ df_subset_div_q[[6]])
    r2_birdnetRe <- summary(lm_birdnetRe)$r.squared
    
    r2_results <- rbind(r2_results, data.frame(
      Model = "BirdNET_retrained",
      Threshold = 0.5,
      Diversity = divTypes[i],
      q = q,
      R2 = r2_birdnetRe
    ))
    
    plot(df_subset_div_q[[6]], df_subset_div_q[[3]], 
         pch = 1,
         col = adjustcolor(birdnetRe_col, alpha.f = 0.4))
    abline(lm_birdnetRe, col = birdnetRe_col, lwd = 2)
    
    # Add R² to the plot
    usr_coords <- par("usr") 
    text(x = usr_coords[1] + (usr_coords[2] - usr_coords[1]) * 0.22, 
         y = usr_coords[4] - (usr_coords[4] - usr_coords[3]) * 0.1,  
         labels = paste("R² =", round(r2_birdnetRe, 2)), 
         col = birdnetRe_col, 
         cex = 1.2) 
    
    # Experts vs. RFC 
    lm_rfc <- lm(df_subset_div_q[[3]] ~ df_subset_div_q[[4]])
    r2_rfc <- summary(lm_rfc)$r.squared
    
    # Add R² for RFC
    r2_results <- rbind(r2_results, data.frame(
      Model = "RFC",
      Threshold = 0.5,
      Diversity = divTypes[i],
      q = q,
      R2 = r2_rfc
    ))
  
    plot(df_subset_div_q[[4]], df_subset_div_q[[3]],  
       pch = 1,
       col = adjustcolor(rfc_col, alpha.f = 0.4))
    abline(lm_rfc, col = rfc_col, lwd = 2)
  
    # Add R² to the plot
    usr_coords <- par("usr") 
    text(x = usr_coords[1] + (usr_coords[2] - usr_coords[1]) * 0.22,  
         y = usr_coords[4] - (usr_coords[4] - usr_coords[3]) * 0.1, 
         labels = paste("R² =", round(r2_rfc, 2)), 
         col = rfc_col, 
         cex = 1.2)
    
    # Experts vs. Perch 
    lm_perch <- lm(df_subset_div_q[[3]] ~ df_subset_div_q[[7]])
    r2_perch <- summary(lm_perch)$r.squared
    
    # Add R² for RFC
    r2_results <- rbind(r2_results, data.frame(
      Model = "Perch",
      Threshold = 0.5,
      Diversity = divTypes[i],
      q = q,
      R2 = r2_perch
    ))
    
    plot(df_subset_div_q[[7]], df_subset_div_q[[3]],  
         pch = 1,
         col = adjustcolor(perch_col, alpha.f = 0.4))
    abline(lm_perch, col = perch_col, lwd = 2)
    
    # Add R² to the plot
    usr_coords <- par("usr") 
    text(x = usr_coords[1] + (usr_coords[2] - usr_coords[1]) * 0.22,  
         y = usr_coords[4] - (usr_coords[4] - usr_coords[3]) * 0.1, 
         labels = paste("R² =", round(r2_perch, 2)), 
         col = perch_col, 
         cex = 1.2)
  }

  # Top title
  mtext(titles[i], side = 3, line = 1, outer = TRUE, at = 0.50, cex = 1.4, font = 1)
  
  # Bottom
  mtext(
    "BirdNET",
    side = 1, line = 3, outer = TRUE,
    at = 0.125, cex = 1
  )
  
  mtext(
    "BirdNET-R",
    side = 1, line = 3, outer = TRUE,
    at = 0.375, cex = 1
  )
  
  mtext(
    "RFCx",
    side = 1, line = 3, outer = TRUE,
    at = 0.625, cex = 1
  )
  
  mtext(
    "Perch",
    side = 1, line = 3, outer = TRUE,
    at = 0.875, cex = 1
  )
  
  # Bottom axis label (shared)
  mtext("Diversity", side = 1, outer = TRUE, line = 1, cex = 0.8)
  
  # Left
  mtext("Experts", side = 2, line = 3, outer = TRUE, at = 0.50, cex = 1, font = 1)
  
  # Left axis label (shared)
  mtext("Diversity", side = 2, outer = TRUE, line = 1, cex = 0.8)
  
  # Right 
  mtext("q = 0", side = 4, line = 1, outer = TRUE, at = 0.83, cex = 1, font = 1)
  mtext("q = 1", side = 4, line = 1, outer = TRUE, at = 0.5, cex = 1, font = 1)
  mtext("q = 2", side = 4, line = 1, outer = TRUE, at = 0.17, cex = 1, font = 1)

  dev.off()
  
}


#-------------------------------------
## Plot Alpha-Diversity (Treshold 0.9)
#-------------------------------------

divTypes <- c("TD", "PD", "FD") 
titles <- c("Taxonomic Alpha Diversity (Threshold 0.9)", "Phylogenetic Alpha Diversity (Threshold 0.9)", "Functional Alpha Diversity (Threshold 0.9)") 

for (i in seq_along(divTypes)) {
  col_range <- c(1:2, (3:6) + (i - 1) * 4)
  df_subset_div <- alphadiv_09[, col_range]  # Extract columns
  
  # Correctly format the file name using paste0()
  png_filename <- paste0("Plots/alphadiv/", divTypes[i], "_Threshold0.9.png")
  png(
    png_filename,
    width = 220,
    height = 200,
    units = "mm",
    res = 1000
  )
  
  # Layout for 4 plots
  layout(
    matrix(1:12, nrow = 3, ncol = 4, byrow = TRUE),
    widths = rep(1, 4),
    heights = rep(1, 3)
  )
  
  par(mar = c(2, 2, 1, 1),    # inner margins: bottom, left, top, right
      oma = c(5, 5, 3, 3))    # outer margins for shared axes and title
  par(bg = "white")
  
  # Define colors for consistency
  birdnet_col <- "#1f78b4"
  birdnetRe_col <- "#6a3d9a"
  rfc_col <- "#33a02c"
  perch_col     <- "#e66101"
  
  # Define q orders
  q_orders <- c(0, 1, 2)
  
  # Loop through q orders and create the plots
  for (q in q_orders) {
    df_subset_div_q <- df_subset_div %>% filter(Order.q == q)
    
    # Experts vs. BirdNET 
    lm_birdnet <- lm(df_subset_div_q[[3]] ~ df_subset_div_q[[5]])
    r2_birdnet <- summary(lm_birdnet)$r.squared
    
    r2_results <- rbind(r2_results, data.frame(
      Model = "BirdNET",
      Threshold = 0.9,
      Diversity = divTypes[i],
      q = q,  
      R2 = r2_birdnet
    ))
    
    plot(df_subset_div_q[[5]], df_subset_div_q[[3]],
         pch = 1,
         col = adjustcolor(birdnet_col, alpha.f = 0.4))
    abline(lm_birdnet, col = birdnet_col, lwd = 2)
    
    # Add R² to the plot
    usr_coords <- par("usr") 
    text(x = usr_coords[1] + (usr_coords[2] - usr_coords[1]) * 0.22, 
         y = usr_coords[4] - (usr_coords[4] - usr_coords[3]) * 0.1,  
         labels = paste("R² =", round(r2_birdnet, 2)), 
         col = birdnet_col, 
         cex = 1.2)  
    
    # Experts vs. BirdNET_retrained 
    lm_birdnetRe <- lm(df_subset_div_q[[3]] ~ df_subset_div_q[[6]])
    r2_birdnetRe <- summary(lm_birdnetRe)$r.squared
    
    r2_results <- rbind(r2_results, data.frame(
      Model = "BirdNET_retrained",
      Threshold = 0.9,
      Diversity = divTypes[i],
      q = q,
      R2 = r2_birdnetRe
    ))
    
    plot(df_subset_div_q[[6]], df_subset_div_q[[3]], 
         pch = 1,
         col = adjustcolor(birdnetRe_col, alpha.f = 0.4))
    abline(lm_birdnetRe, col = birdnetRe_col, lwd = 2)
    
    # Add R² to the plot
    usr_coords <- par("usr") 
    text(x = usr_coords[1] + (usr_coords[2] - usr_coords[1]) * 0.22, 
         y = usr_coords[4] - (usr_coords[4] - usr_coords[3]) * 0.1,  
         labels = paste("R² =", round(r2_birdnetRe, 2)), 
         col = birdnetRe_col, 
         cex = 1.2) 
    
    # Experts vs. RFC 
    lm_rfc <- lm(df_subset_div_q[[3]] ~ df_subset_div_q[[4]])
    r2_rfc <- summary(lm_rfc)$r.squared
    
    # Add R² for RFC
    r2_results <- rbind(r2_results, data.frame(
      Model = "RFC",
      Threshold = 0.9,
      Diversity = divTypes[i],
      q = q,
      R2 = r2_rfc
    ))
    
    plot(df_subset_div_q[[4]], df_subset_div_q[[3]], 
         pch = 1,
         col = adjustcolor(rfc_col, alpha.f = 0.4))
    abline(lm_rfc, col = rfc_col, lwd = 2)
    
    # Add R² to the plot
    usr_coords <- par("usr") 
    text(x = usr_coords[1] + (usr_coords[2] - usr_coords[1]) * 0.22,  
         y = usr_coords[4] - (usr_coords[4] - usr_coords[3]) * 0.1, 
         labels = paste("R² =", round(r2_rfc, 2)), 
         col = rfc_col, 
         cex = 1.2)
    
    # Perch: no result available for threshold 0.9
    plot.new()
    box()
    
    text(
      x = 0.5,
      y = 0.5,
      labels = "No estimate",
      col = perch_col,
      cex = 1.2
    )
  }
  
  # Top title
  mtext(titles[i], side = 3, line = 1, outer = TRUE, at = 0.50, cex = 1.4, font = 1)
  
  # Bottom
  mtext(
    "BirdNET",
    side = 1, line = 3, outer = TRUE,
    at = 0.125, cex = 1
  )
  
  mtext(
    "BirdNET-R",
    side = 1, line = 3, outer = TRUE,
    at = 0.375, cex = 1
  )
  
  mtext(
    "RFCx",
    side = 1, line = 3, outer = TRUE,
    at = 0.625, cex = 1
  )
  
  mtext(
    "Perch",
    side = 1, line = 3, outer = TRUE,
    at = 0.875, cex = 1
  )
  
  # Bottom axis label (shared)
  mtext("Diversity", side = 1, outer = TRUE, line = 1, cex = 0.8)
  
  # Left
  mtext("Experts", side = 2, line = 3, outer = TRUE, at = 0.50, cex = 1, font = 1)
  
  # Left axis label (shared)
  mtext("Diversity", side = 2, outer = TRUE, line = 1, cex = 0.8)
  
  # Right 
  mtext("q = 0", side = 4, line = 1, outer = TRUE, at = 0.83, cex = 1, font = 1)
  mtext("q = 1", side = 4, line = 1, outer = TRUE, at = 0.5, cex = 1, font = 1)
  mtext("q = 2", side = 4, line = 1, outer = TRUE, at = 0.17, cex = 1, font = 1)
  
  dev.off()
  
}

write.csv(r2_results, "Data/R2_alpha.csv", row.names = FALSE)




