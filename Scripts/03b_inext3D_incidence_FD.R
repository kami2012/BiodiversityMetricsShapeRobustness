rm(list=ls(all=TRUE))
Sys.setenv(LANG = "en")


library(iNEXT.3D)

load(file = "data/bird_list_incidence_avonet.rda")




FD_obs_inci <- iNEXT3D(data = birds_avo_inci, diversity = 'FD', q = c(0, 1, 2), datatype = 'incidence_raw', 
                  nboot = 999, FDdistM = distM)
save(FD_obs_inci, file = "data/FD_obs_inci.rda")




FD_est64_inci <- estimate3D(data = birds_avo_inci, diversity = 'FD', q = c(0, 1, 2), datatype = 'incidence_raw', base = 'coverage',
                       level = 0.64, nboot = 999, FDdistM = distM)
save(FD_est64_inci, file = "data/FD_est64_inci.rda")


FD_est90_inci <- estimate3D(data = birds_avo_inci, diversity = 'FD', q = c(0, 1, 2), datatype = 'incidence_raw', base = 'coverage',
                       level = 0.90, nboot = 999, FDdistM = distM)
save(FD_est90_inci, file = "data/FD_est90_inci.rda")





########################################################################################
### without loud species

distM <- distM_q
birds_avo <- birds_avo_q_inci


FD_obsqq <- iNEXT3D(data = birds_avo, diversity = 'FD', q = c(0, 1, 2), datatype = 'incidence_raw', 
                    nboot = 999, FDdistM = distM)
save(FD_obsqq, file = "data/FD_obsqq.rda")




FD_est75qq <- estimate3D(data = birds_avo, diversity = 'FD', q = c(0, 1, 2), datatype = 'incidence_raw', base = 'coverage',
                         level = 0.75, nboot = 999, FDdistM = distM)
save(FD_est75qq, file = "data/FD_est75qq.rda")


FD_est90qq <- estimate3D(data = birds_avo, diversity = 'FD', q = c(0, 1, 2), datatype = 'incidence_raw', base = 'coverage',
                         level = 0.90, nboot = 999, FDdistM = distM)
save(FD_est90qq, file = "data/FD_est90qq.rda")


