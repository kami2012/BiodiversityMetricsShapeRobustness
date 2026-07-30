rm(list=ls(all=TRUE))
Sys.setenv(LANG = "en")


library(iNEXT.3D)
library(ape)

## =============================================================== ##
## Calculate estimated alpha diversity (TD, PD, FD; q = (0, 1, 2))


#--------------
## Load data ##
#--------------
  
# Load taxonomic diversity data
load("Data/5_perch/Threshold_0.5/alphadiv/com_td_inci.RData")

# Load phylogenetic diversity data
load("Data/5_perch/Threshold_0.5/alphadiv/com_pd_inci.RData")
load(file = "Data/5_perch/Threshold_0.5/bird_tree.rda")

# Load functional diversity data
load("Data/5_perch/Threshold_0.5/alphadiv/com_fd_inci.RData")
load(file = "Data/5_perch/Threshold_0.5/trait_matrix.rda")


#--------------------------------------------
## Compute and plot Sampling Coverage (SC) ##
#--------------------------------------------

# Use function DataInfo3D in the package "iNEXT.3D" to compute the sampling coverage (SC) 
info <- DataInfo3D(com_td_inci, diversity = 'TD', datatype = "incidence_raw")

zero_assemblages <- sapply(
  com_td_inci,
  function(x) all(x == 0, na.rm = TRUE)
)

which(zero_assemblages)

length(com_td_inci)
sum(zero_assemblages)
mean(zero_assemblages)


com_td <- read.csv("Data/5_perch/Threshold_0.5/betadiv/com_td.csv", header=TRUE, check.names=FALSE) 

# Take the median of the extrapolated Sampling Coverages (2T) as Sampling Coverage (SC)
SC <- median(info$`SC(2T)`) # 0.98482377

# Histogram of the extrapolated Sampling Coverages (2T)
#png("Plots/5_perch/Threshold_0.5/histogram_sc.png")

#hist(info[1:85, "SC(2T)"], 
#     main = "Extrapolated Sampling Coverages (SC(2T)) of the 85 plots", 
#     xlab = "SC(2T)", 
#     col = "lightblue", 
#     border = "black")

# Line for the chosen Sampling Coverage (SC)
#abline(v = SC, col = "blue", lwd = 2, lty = 2)

# Label the SC line
#text(x = SC, y = par("usr")[4] * 0.8, labels = "median = SC", col = "blue", pos = 4)

#dev.off()


#-----------------------------------------------------------------
## Calculate estimated / coverage-based diversity (TD, PD, FD)  ##
#-----------------------------------------------------------------

# Taxonomic Diversity
TD_est_inci <- estimate3D(data = com_td_inci, diversity = 'TD', q = c(0, 1, 2), 
                       datatype = 'incidence_raw', base = 'coverage', level = SC, nboot = 2)
save(TD_est_inci, file = "Data/5_perch/Threshold_0.5/alphadiv/TD_est_inci.rda")

# Phylogenetic Diversity
PD_est_inci <- estimate3D(data = com_pd_inci, diversity = 'PD', q = c(0, 1, 2), 
                       datatype = 'incidence_raw', base = 'coverage', level = SC, nboot = 2, 
                       PDtree = tr, PDreftime = NULL)
save(PD_est_inci, file = "Data/5_perch/Threshold_0.5/alphadiv/PD_est_inci.rda")

# Functional Diversity
FD_est_inci <- estimate3D(data = com_fd_inci, diversity = 'FD', q = c(0, 1, 2), 
                          datatype = 'incidence_raw', base = 'coverage', level = SC, nboot = 2,
                          FDdistM = distM)
save(FD_est_inci, file = "Data/5_perch/Threshold_0.5/alphadiv/FD_est_inci.rda")




