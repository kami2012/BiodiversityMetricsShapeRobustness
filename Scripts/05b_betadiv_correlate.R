rm(list=ls(all=TRUE))
Sys.setenv(LANG = "en")

## ============================================================================================================ ##
## Test Correlation of Beta-Diversity (TD, PD, FD; q = (0, 1, 2)) between expert annotations and AI detections


#--------------
## Load data ##
#--------------

# experts
experts_nmds1 <- read.csv("Data/1_experts/betadiv/categories_nmds1.csv", row.names = NULL)
# Sort by Plot_ID
experts_nmds1 <- experts_nmds1[order(experts_nmds1[, 1]), ]
# Subset columns 9 (nmds axis1) to the end
experts_nmds1 <- experts_nmds1[, 9:ncol(experts_nmds1)]

# rfc
rfc_05_nmds1 <- read.csv("Data/2_rainforest_connection/Threshold_0.5/betadiv/categories_nmds1.csv")
# Sort by Plot_ID
rfc_05_nmds1 <- rfc_05_nmds1[order(rfc_05_nmds1[, 1]), ]
# Subset columns 9 (nmds axis1) to the end
rfc_05_nmds1 <- rfc_05_nmds1[, 9:ncol(rfc_05_nmds1)]

rfc_09_nmds1 <- read.csv("Data/2_rainforest_connection/Threshold_0.9/betadiv/categories_nmds1.csv")
# Sort by Plot_ID
rfc_09_nmds1 <- rfc_09_nmds1[order(rfc_09_nmds1[, 1]), ]
# Subset columns 9 (nmds axis1) to the end
rfc_09_nmds1 <- rfc_09_nmds1[, 9:ncol(rfc_09_nmds1)]

# birdNET
birdNET_05_nmds1 <- read.csv("Data/3_birdNET/Threshold_0.5/betadiv/categories_nmds1.csv")
# Sort by Plot_ID
birdNET_05_nmds1 <- birdNET_05_nmds1[order(birdNET_05_nmds1[, 1]), ]
# Subset columns 9 (nmds axis1) to the end
birdNET_05_nmds1 <- birdNET_05_nmds1[, 9:ncol(birdNET_05_nmds1)]

birdNET_09_nmds1 <- read.csv("Data/3_birdNET/Threshold_0.9/betadiv/categories_nmds1.csv")
# Sort by Plot_ID
birdNET_09_nmds1 <- birdNET_09_nmds1[order(birdNET_09_nmds1[, 1]), ]
# Subset columns 9 (nmds axis1) to the end
birdNET_09_nmds1 <- birdNET_09_nmds1[, 9:ncol(birdNET_09_nmds1)]

# birdNET_retrained
birdNETRe_05_nmds1 <- read.csv("Data/4_birdNET_retrained/Threshold_0.5/betadiv/categories_nmds1.csv")
# Sort by Plot_ID
birdNETRe_05_nmds1 <- birdNETRe_05_nmds1[order(birdNETRe_05_nmds1[, 1]), ]
# Subset columns 9 (nmds axis1) to the end
birdNETRe_05_nmds1 <- birdNETRe_05_nmds1[, 9:ncol(birdNETRe_05_nmds1)]

birdNETRe_09_nmds1 <- read.csv("Data/4_birdNET_retrained/Threshold_0.9/betadiv/categories_nmds1.csv")
# Sort by Plot_ID
birdNETRe_09_nmds1 <- birdNETRe_09_nmds1[order(birdNETRe_09_nmds1[, 1]), ]
# Subset columns 9 (nmds axis1) to the end
birdNETRe_09_nmds1 <- birdNETRe_09_nmds1[, 9:ncol(birdNETRe_09_nmds1)]

# perch
perch_05_nmds1 <- read.csv("Data/5_perch/Threshold_0.5/betadiv/categories_nmds1.csv")
# Sort by Plot_ID
perch_05_nmds1 <- perch_05_nmds1[order(perch_05_nmds1[, 1]), ]
# Subset columns 9 (nmds axis1) to the end
perch_05_nmds1 <- perch_05_nmds1[, 9:ncol(perch_05_nmds1)]


#-------------------------------------
## Plot Beta-Diversity (Treshold 0.5)
#-------------------------------------

# Save R^2
r2_results <- data.frame(Model = character(),
                         Threshold = numeric(),
                         Diversity = character(),
                         q = numeric(),
                         R2 = numeric(),
                         stringsAsFactors = FALSE)

# Iterate over columns 1 to n in chunks of 3
divTypes <- c("TD", "PD", "FD") 
titles <- c("Taxonomic Beta Diversity (Threshold 0.5)", "Phylogenetic Beta Diversity (Threshold 0.5)", "Functional Beta Diversity (Threshold 0.5)") 

# Define the number of columns per iteration
cols_per_iter <- 3
col_start <- 1

for (i in seq_along(divTypes)) {
  
  # Iterate over columns in sets of 3
  while (col_start <= ncol(experts_nmds1)) {
    
    col_end <- min(col_start + 2, ncol(experts_nmds1))  # Ensure col_end does not exceed total columns
    
    # Extract subsets of data
    exp_subset_div <- experts_nmds1[, col_start:col_end]  # Extract columns for experts
    rfc_subset_div <- rfc_05_nmds1[, col_start:col_end]   # Extract columns for RFC
    birdnet_subset_div <- birdNET_05_nmds1[, col_start:col_end]  # Extract columns for BirdNET
    birdnetRe_subset_div <- birdNETRe_05_nmds1[, col_start:col_end]  # Extract columns for BirdNET_retrained
    perch_subset_div <- perch_05_nmds1[, col_start:col_end]  # Extract columns for BirdNET
    
    png_filename <- paste0("Plots/betadiv/", divTypes[i], "_Threshold0.5", ".png")
    png(png_filename, width = 220, height = 200, units = "mm", res = 1000)
    
    # Layout for 3 plots
    layout(matrix(1:12, ncol = 4, byrow = TRUE),
           widths = rep(1, 4),
           heights = rep(1, 3))
    
    par(mar = c(2, 2, 1, 1),    # inner margins: bottom, left, top, right
        oma = c(5, 5, 3, 3))    # outer margins for shared axes and title
    par(bg = "white")
    
    # Define colors for consistency
    birdnet_col <- "#1f78b4"
    birdnetRe_col <- "#6a3d9a"
    rfc_col <- "#33a02c"
    perch_col <- "#e66101"
    
    # Loop through q orders (0, 1, 2) 
    for (j in 1:cols_per_iter) {
      # Extract the j-th column from the subset
      exp_q <- exp_subset_div[, j]
      rfc_q <- rfc_subset_div[, j]
      birdnet_q <- birdnet_subset_div[, j]
      birdnetRe_q <- birdnetRe_subset_div[, j]
      perch_q <- perch_subset_div[, j]
      
      
      # ---------- Experts vs. BirdNET ------------
      lm_birdnet <- lm(exp_q ~ birdnet_q)
      r2_birdnet <- summary(lm_birdnet)$r.squared
      
      r2_results <- rbind(r2_results, data.frame(
        Model = "BirdNET",
        Threshold = 0.5,
        Diversity = divTypes[i],
        q = j - 1,  # q values are 0, 1, 2 corresponding to j = 1, 2, 3
        R2 = r2_birdnet
      ))
      
      plot(birdnet_q, exp_q, 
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
      
      # ---------- Experts vs. BirdNET_retrained ----------
      lm_birdnetRe <- lm(exp_q ~ birdnetRe_q)
      r2_birdnetRe <- summary(lm_birdnetRe)$r.squared
      
      r2_results <- rbind(r2_results, data.frame(
        Model = "BirdNET_retrained",
        Threshold = 0.5,
        Diversity = divTypes[i],
        q = j - 1,  # q values are 0, 1, 2 corresponding to j = 1, 2, 3
        R2 = r2_birdnetRe
      ))
      
      plot(birdnetRe_q, exp_q, 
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
      
      # ---------- Experts vs. RFC ----------
      lm_rfc <- lm(exp_q ~ rfc_q)
      r2_rfc <- summary(lm_rfc)$r.squared
      
      # Add R² for RFC
      r2_results <- rbind(r2_results, data.frame(
        Model = "RFC",
        Threshold = 0.5,
        Diversity = divTypes[i],
        q = j - 1,
        R2 = r2_rfc
      ))
      
      plot(rfc_q, exp_q, 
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
      
      # ---------- Experts vs. Perch ------------
      lm_perch <- lm(exp_q ~ perch_q)
      r2_perch <- summary(lm_perch)$r.squared
      
      r2_results <- rbind(r2_results, data.frame(
        Model = "Perch",
        Threshold = 0.5,
        Diversity = divTypes[i],
        q = j - 1,  # q values are 0, 1, 2 corresponding to j = 1, 2, 3
        R2 = r2_perch
      ))
      
      plot(perch_q, exp_q, 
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
    mtext("BirdNET", side = 1, line = 3, outer = TRUE, at = 0.125, cex = 1, font = 1)
    mtext("BirdNET-R", side = 1, line = 3, outer = TRUE, at = 0.375, cex = 1, font = 1)
    mtext("RFCx", side = 1, line = 3, outer = TRUE, at = 0.625, cex = 1, font = 1)
    mtext("Perch", side = 1, line = 3, outer = TRUE, at = 0.875, cex = 1, font = 1)
    
    # Bottom axis label (shared)
    mtext("NMDS1", side = 1, outer = TRUE, line = 1, cex = 0.8)
    
    # Left
    mtext("Experts", side = 2, line = 3, outer = TRUE, at = 0.50, cex = 1, font = 1)
    
    # Left axis label (shared)
    mtext("NMDS1", side = 2, outer = TRUE, line = 1, cex = 0.8)
    
    # Right 
    mtext("q = 0", side = 4, line = 1, outer = TRUE, at = 0.83, cex = 1, font = 1)
    mtext("q = 1", side = 4, line = 1, outer = TRUE, at = 0.5, cex = 1, font = 1)
    mtext("q = 2", side = 4, line = 1, outer = TRUE, at = 0.17, cex = 1, font = 1)
    
    dev.off()
    
    col_start <- col_start + cols_per_iter  # Increment col_start by the number of columns iterated over
    i = i + 1
  }
}


#-------------------------------------
## Plot Beta-Diversity (Treshold 0.9)
#-------------------------------------

# Iterate over columns 1 to n in chunks of 3
divTypes <- c("TD", "PD", "FD") 
titles <- c("Taxonomic Beta Diversity (Threshold 0.9)", "Phylogenetic Beta Diversity (Threshold 0.9)", "Functional Beta Diversity (Threshold 0.9)") 

# Define the number of columns per iteration
cols_per_iter <- 3
col_start <- 1

for (i in seq_along(divTypes)) {
  
  # Iterate over columns in sets of 3
  while (col_start <= ncol(experts_nmds1)) {
    
    col_end <- min(col_start + 2, ncol(experts_nmds1))  # Ensure col_end does not exceed total columns
    
    # Extract subsets of data
    exp_subset_div <- experts_nmds1[, col_start:col_end]  # Extract columns for experts
    rfc_subset_div <- rfc_09_nmds1[, col_start:col_end]   # Extract columns for RFC
    birdnet_subset_div <- birdNET_09_nmds1[, col_start:col_end]  # Extract columns for BirdNET
    birdnetRe_subset_div <- birdNETRe_09_nmds1[, col_start:col_end]  # Extract columns for BirdNET_retrained
    
    png_filename <- paste0("Plots/betadiv/", divTypes[i], "_Threshold0.9", ".png")
    png(png_filename, width = 220, height = 200, units = "mm", res = 1000)
    
    # Layout for 3 plots
    layout(matrix(1:12, ncol = 4, byrow = TRUE),
           widths = rep(1, 4),
           heights = rep(1, 3))
    
    par(mar = c(2, 2, 1, 1),    # inner margins: bottom, left, top, right
        oma = c(5, 5, 3, 3))    # outer margins for shared axes and title
    par(bg = "white")
    
    # Define colors for consistency
    birdnet_col <- "#1f78b4"
    birdnetRe_col <- "#6a3d9a"
    rfc_col <- "#33a02c"
    perch_col <- "#e66101"
    
    # Loop through q orders (0, 1, 2) 
    for (j in 1:cols_per_iter) {
      # Extract the j-th column from the subset
      exp_q <- exp_subset_div[, j]
      rfc_q <- rfc_subset_div[, j]
      birdnet_q <- birdnet_subset_div[, j]
      birdnetRe_q <- birdnetRe_subset_div[, j]
      
      
      # ---------- Experts vs. BirdNET ------------
      lm_birdnet <- lm(exp_q ~ birdnet_q)
      r2_birdnet <- summary(lm_birdnet)$r.squared
      
      r2_results <- rbind(r2_results, data.frame(
        Model = "BirdNET",
        Threshold = 0.9,
        Diversity = divTypes[i],
        q = j - 1,  # q values are 0, 1, 2 corresponding to j = 1, 2, 3
        R2 = r2_birdnet
      ))
      
      plot(birdnet_q, exp_q, 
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
      
      # ---------- Experts vs. BirdNET_retrained ----------
      lm_birdnetRe <- lm(exp_q ~ birdnetRe_q)
      r2_birdnetRe <- summary(lm_birdnetRe)$r.squared
      
      r2_results <- rbind(r2_results, data.frame(
        Model = "BirdNET_retrained",
        Threshold = 0.9,
        Diversity = divTypes[i],
        q = j - 1,  # q values are 0, 1, 2 corresponding to j = 1, 2, 3
        R2 = r2_birdnetRe
      ))
      
      plot(birdnetRe_q, exp_q, 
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
      
      # ---------- Experts vs. RFC ----------
      lm_rfc <- lm(exp_q ~ rfc_q)
      r2_rfc <- summary(lm_rfc)$r.squared
      
      # Add R² for RFC
      r2_results <- rbind(r2_results, data.frame(
        Model = "RFC",
        Threshold = 0.9,
        Diversity = divTypes[i],
        q = j - 1,
        R2 = r2_rfc
      ))
      
      plot(rfc_q, exp_q, 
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
      
      # ---------- Experts vs. Perch ----------
      plot.new()
      
      text(
        0.5,
        0.5,
        "No estimate",
        col = perch_col,
        cex = 1.3,
        font = 1
      )
    }
    
    # Top title
    mtext(titles[i], side = 3, line = 1, outer = TRUE, at = 0.50, cex = 1.4, font = 1)
    
    # Bottom
    mtext("BirdNET", side = 1, line = 3, outer = TRUE, at = 0.125, cex = 1, font = 1)
    mtext("BirdNET-R", side = 1, line = 3, outer = TRUE, at = 0.375, cex = 1, font = 1)
    mtext("RFCx", side = 1, line = 3, outer = TRUE, at = 0.625, cex = 1, font = 1)
    mtext("Perch", side = 1, line = 3, outer = TRUE, at = 0.875, cex = 1, font = 1)
    
    # Bottom axis label (shared)
    mtext("NMDS1", side = 1, outer = TRUE, line = 1, cex = 0.8)
    
    # Left
    mtext("Experts", side = 2, line = 3, outer = TRUE, at = 0.50, cex = 1, font = 1)
    
    # Left axis label (shared)
    mtext("NMDS1", side = 2, outer = TRUE, line = 1, cex = 0.8)
    
    # Right 
    mtext("q = 0", side = 4, line = 1, outer = TRUE, at = 0.83, cex = 1, font = 1)
    mtext("q = 1", side = 4, line = 1, outer = TRUE, at = 0.5, cex = 1, font = 1)
    mtext("q = 2", side = 4, line = 1, outer = TRUE, at = 0.17, cex = 1, font = 1)
    
    dev.off()
    
    col_start <- col_start + cols_per_iter  # Increment col_start by the number of columns you iterated over
    i = i + 1
  }
}

write.csv(r2_results, "Data/R2_beta.csv", row.names = FALSE)












































