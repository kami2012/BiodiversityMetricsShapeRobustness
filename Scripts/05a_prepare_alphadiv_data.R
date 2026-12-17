rm(list=ls(all=TRUE))
Sys.setenv(LANG = "en")

library(dplyr)


## ============================================================================================================ ##
## Prepare alpha-diversity data for robustness analysis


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


write.csv(alphadiv, "Data/alphadiv.csv", row.names = FALSE)
