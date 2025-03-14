# Clear workspace
rm(list = ls(all = TRUE))

# Set user library path
.libPaths("~/R/library")

# Install and load required packages
if (!requireNamespace("iNEXT.3D", quietly = TRUE)) {
  install.packages("iNEXT.3D", lib = "~/R/library")
}
library(iNEXT.3D, lib.loc = "~/R/library")

if (!requireNamespace("ape", quietly = TRUE)) {
  install.packages("ape", lib = "~/R/library")
}
library(ape, lib.loc = "~/R/library")


## ================================================================================================ ##
## Calculate estimated alpha diversity (TD, PD, FD; q = (0, 1, 2))


#--------------
## Load data ##
#--------------
  
# Load taxonomic diversity data
load("/data/42-julia-hpc-bio-zoo3/sok73hu/2_KI_ecuador/Data/2_rainforest_connection/Threshold_0.9/alphadiv/com_td_inci.RData")

# Load phylogenetic diversity data
load("/data/42-julia-hpc-bio-zoo3/sok73hu/2_KI_ecuador/Data/2_rainforest_connection/Threshold_0.9/alphadiv/com_pd_inci.RData")
load(file = "/data/42-julia-hpc-bio-zoo3/sok73hu/2_KI_ecuador/Data/2_rainforest_connection/Threshold_0.9/bird_tree.rda")

# Load functional diversity data
load("/data/42-julia-hpc-bio-zoo3/sok73hu/2_KI_ecuador/Data/2_rainforest_connection/Threshold_0.9/alphadiv/com_fd_inci.RData")
load(file = "/data/42-julia-hpc-bio-zoo3/sok73hu/2_KI_ecuador/Data/2_rainforest_connection/Threshold_0.9/trait_matrix.rda")


#--------------------------------------------
## Compute Sampling Coverage (SC) ##
#--------------------------------------------

# Use function DataInfo3D in the package "iNEXT.3D" to compute the sampling coverage (SC) 
info <- DataInfo3D(com_td_inci, diversity = 'TD', datatype = "incidence_raw")
# Take the median of the extrapolated Sampling Coverages (2T) as Sampling Coverage (SC)
SC <- median(info$`SC(2T)`) # 0.9903227



#-----------------------------------------------------------------
## Calculate estimated / coverage-based diversity (TD, PD, FD)  ##
#-----------------------------------------------------------------

# Taxonomic Diversity
TD_est_inci <- estimate3D(data = com_td_inci, diversity = 'TD', q = c(0, 1, 2), 
                       datatype = 'incidence_raw', base = 'coverage', level = SC, nboot = 999)
save(TD_est_inci, file = "/data/42-julia-hpc-bio-zoo3/sok73hu/2_KI_ecuador/Data/2_rainforest_connection/Threshold_0.9/alphadiv/TD_est_inci.rda")

# Phylogenetic Diversity
PD_est_inci <- estimate3D(data = com_pd_inci, diversity = 'PD', q = c(0, 1, 2), 
                       datatype = 'incidence_raw', base = 'coverage', level = SC, nboot = 999, 
                       PDtree = tr, PDreftime = NULL)
save(PD_est_inci, file = "/data/42-julia-hpc-bio-zoo3/sok73hu/2_KI_ecuador/Data/2_rainforest_connection/Threshold_0.9/alphadiv/PD_est_inci.rda")

# Functional Diversity
FD_est_inci <- estimate3D(data = com_fd_inci, diversity = 'FD', q = c(0, 1, 2), 
                          datatype = 'incidence_raw', base = 'coverage', level = SC, nboot = 999,
                          FDdistM = distM)
save(FD_est_inci, file = "/data/42-julia-hpc-bio-zoo3/sok73hu/2_KI_ecuador/Data/2_rainforest_connection/Threshold_0.9/alphadiv/FD_est_inci.rda")




