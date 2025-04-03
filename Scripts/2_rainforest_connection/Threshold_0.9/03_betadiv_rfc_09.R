rm(list=ls(all=TRUE))
Sys.setenv(LANG = "en")

library(iNEXT.3D)
library(iNEXT.beta3D)
library(snowfall)

# Working directory
setwd("E:/Manuscripts/2_KI_ecuador")
#setwd("/data/42-julia-hpc-bio-zoo3/sok73hu/2_KI_ecuador/")


# DivPair Demo by Joerg and Anne
# updated by Oliver, 15.04.2024
source("Scripts/DivPairCoverage_V2.R")



## ==============================================================##
## Calculate estimated beta diversity (TD, PD, FD; q = (0, 1, 2))


#--------------
## Load data ##
#--------------

# Load taxonomic diversity data
com_td <- read.csv("Data/2_rainforest_connection/Threshold_0.9/betadiv/com_td.csv", row.names = NULL)

# Load phylogenetic diversity data
com_pd <- read.csv("Data/2_rainforest_connection/Threshold_0.9/betadiv/com_pd.csv", row.names = NULL)
load(file = "Data/2_rainforest_connection/Threshold_0.9/bird_tree.rda")

# Load functional diversity data
com_fd <- read.csv("Data/2_rainforest_connection/Threshold_0.9/betadiv/com_fd.csv", row.names = NULL, check.names = FALSE)
load(file = "Data/2_rainforest_connection/Threshold_0.9/trait_matrix.rda")

# Load com_td_inci for computing SC
load("Data/2_rainforest_connection/Threshold_0.9/alphadiv/com_td_inci.RData")


#--------------------------------------------
## Compute Sampling Coverage (SC) ##
#--------------------------------------------

# Use function DataInfo3D in the package "iNEXT.3D" to compute the sampling coverage (SC) 
info <- DataInfo3D(com_td_inci, diversity = 'TD', datatype = "incidence_raw")
# Take the median of the extrapolated Sampling Coverages (2T) as Sampling Coverage (SC)
SC <- median(info$`SC(2T)`) # 0.9956312


#----------------------------------------------------------------------
## Calculate estimated / coverage-based beta diversity (TD, PD, FD)  ##
#----------------------------------------------------------------------

########################## Coverage-based (with computed SC) ################################

## Use function iNEXTbeta3D_pair3D AND sample coverage to compute similarity index.

pairwise_TD = iNEXTbeta3D_pair3D(com_td, div0="TD", SC = SC, datatype0 = "incidence_raw", parallel = T, cpus = 8)
save(pairwise_TD, file= "Data/2_rainforest_connection/Threshold_0.9/betadiv/pairwise_TD.rda")


pairwise_PD = iNEXTbeta3D_pair3D(com_pd, div0="PD", SC = SC, datatype0 = "incidence_raw", PDTree0 = tr, 
                                   parallel = T, cpus = 8)
save(pairwise_PD, file= "Data/2_rainforest_connection/Threshold_0.9/betadiv/pairwise_PD.rda")


pairwise_FD = iNEXTbeta3D_pair3D(com_fd, div0="FD", SC = SC, datatype0 = "incidence_raw", FDdistM0 = distM, 
                                   parallel = T, cpus = 8)
save(pairwise_FD, file= "Data/2_rainforest_connection/Threshold_0.9/betadiv/pairwise_FD.rda")


save(pairwise_TD, pairwise_PD, pairwise_FD , file= "Data/2_rainforest_connection/Threshold_0.9/betadiv/pairwise_TD_PD_FD.rda")
#load("Data/2_rainforest_connection/Threshold_0.5/betadiv/pairwise_TD_PD_FD.rda")




## Compute dissimilarity matrices for the different diversities (taxonomic, pyhlogenetic and functional) and Hill numbers (q0, q1, q2)

#  Dissimilarity matrices TD 
## estimated
dis_com_q0est_td <- 1- pairwise_TD[["Matrices"]][["jac_est"]]
dis_com_q1est_td <- 1- pairwise_TD[["Matrices"]][["hor_est"]]
dis_com_q2est_td <- 1- pairwise_TD[["Matrices"]][["mor_hor_est"]]



#  Dissimilarity matrices PD
## estimated
dis_com_q0est_pd <- 1- pairwise_PD[["Matrices"]][["jac_est"]]
dis_com_q1est_pd <- 1- pairwise_PD[["Matrices"]][["hor_est"]]
dis_com_q2est_pd <- 1- pairwise_PD[["Matrices"]][["mor_hor_est"]]



#  Dissimilarity matrices FD
## estimated
dis_com_q0est_fd <- 1- pairwise_FD[["Matrices"]][["jac_est"]]
dis_com_q1est_fd <- 1- pairwise_FD[["Matrices"]][["hor_est"]]
dis_com_q2est_fd <- 1- pairwise_FD[["Matrices"]][["mor_hor_est"]]




save(dis_com_q0est_td, dis_com_q1est_td, dis_com_q2est_td , file= "Data/2_rainforest_connection/Threshold_0.5/betadiv/distances_com_exp_tax.rda")
save(dis_com_q0est_pd, dis_com_q1est_pd, dis_com_q2est_pd , file= "Data/2_rainforest_connection/Threshold_0.5/betadiv/distances_com_exp_phy.rda")
save(dis_com_q0est_fd, dis_com_q1est_fd, dis_com_q2est_fd , file= "Data/2_rainforest_connection/Threshold_0.5/betadiv/distances_com_exp_func.rda")






