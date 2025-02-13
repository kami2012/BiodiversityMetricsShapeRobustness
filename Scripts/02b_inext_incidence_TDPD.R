rm(list=ls(all=TRUE))
Sys.setenv(LANG = "en")


library(iNEXT.3D)
library(ape)

# require(remotes)
# install_version("tidytree", version = "0.4.2", repos = "http://cran.us.r-project.org")
# # 

#### load data

load(file = "data/bird_list_incidence.rda")


#### calculate observed and estimated taxonomic diversity 
TD_obs_inci <- iNEXT3D(data = birds_inci, diversity = 'TD', q = c( 0,1, 2), 
                       datatype = 'incidence_raw', nboot = 999)
save(TD_obs_inci, file = "data/TD_obs_inci.rda")



#### select sample coverage level for estimated diversity 

TD_est90_inci <- estimate3D(data = birds_inci, diversity = 'TD', q = c( 0,1, 2), 
                            datatype = 'incidence_raw', base = 'coverage', 
                            level = 0.90, nboot = 999)
save(TD_est90_inci, file = "data/TD_est90_inci.rda")



TD_est64_inci <- estimate3D(data = birds_inci, diversity = 'TD', q = c( 0,1, 2), 
                            datatype = 'incidence_raw', base = 'coverage', 
                            level = 0.64, nboot = 999)
save(TD_est64_inci, file = "data/TD_est64_inci.rda")



##### phylogenetic observed and estimated diversity 
PD_obs_inci <- iNEXT3D(data = birds_inci, diversity = 'PD', q = c(0, 1, 2), 
                       datatype = 'incidence_raw', nboot = 999, PDtree = tr, 
                       PDreftime = NULL)
save(PD_obs_inci, file = "data/PD_obs_inci.rda")


PD_est90_inci <- estimate3D(data = birds_inci, diversity = 'PD', q = c(0, 1, 2), 
                            datatype = 'incidence_raw', base = 'coverage',
                            level = 0.90, nboot = 999, PDtree = tr, PDreftime = NULL)
save(PD_est90_inci, file = "data/PD_est90_inci.rda")


PD_est64_inci <- estimate3D(data = birds_inci, diversity = 'PD', q = c(0, 1, 2), 
                            datatype = 'incidence_raw', base = 'coverage',
                            level = 0.64, nboot = 999, PDtree = tr, PDreftime = NULL)
save(PD_est64_inci, file = "data/PD_est64_inci.rda")


##################################################################

##### without loud species


tr <- tr_q


#### calculate observed and estimated taxonomic diversity 
TD_obsqq <- iNEXT3D(data = birds_q_inci, diversity = 'TD', 
                    q = c( 0,1, 2), datatype = 'incidence_raw', nboot = 999)
save(TD_obsqq, file = "data/TD_obsqq.rda")


# #### select sample coverage level for estimated diversity 
# TD_est75qq <- estimate3D(data = birds_q_inci, diversity = 'TD', q = c( 0,1, 2), datatype = 'incidence_raw', base = 'coverage', 
#                          level = 0.75, nboot = 999)
# save(TD_est75qq, file = "data/TD_est75qq.rda")
# 
# TD_est90qq <- estimate3D(data = birds_q_inci, diversity = 'TD', q = c( 0,1, 2), datatype = 'incidence_raw', base = 'coverage', 
#                          level = 0.90, nboot = 999)
# save(TD_est90qq, file = "data/TD_est90qq.rda")
# 

##### phylogenetic observed and estimated diversity 
PD_obsqq <- iNEXT3D(data = birds_q_inci, diversity = 'PD', q = c(0, 1, 2), datatype = 'incidence_raw', nboot = 999, PDtree = tr, 
                    PDreftime = NULL)
save(PD_obsqq, file = "data/PD_obsqq.rda")


# PD_est75qq <- estimate3D(data = birds_q_inci, diversity = 'PD', q = c(0, 1, 2), datatype = 'incidence_raw', base = 'coverage',
#                          level = 0.75, nboot = 999, PDtree = tr, PDreftime = NULL)
# save(PD_est75qq, file = "data/PD_est75qq.rda")
# 
# 
# PD_est90qq <- estimate3D(data = birds_q_inci, diversity = 'PD', q = c(0, 1, 2), datatype = 'incidence_raw', base = 'coverage',
#                          level = 0.90, nboot = 999, PDtree = tr, PDreftime = NULL)
# save(PD_est90qq, file = "data/PD_est90qq.rda")
# 



