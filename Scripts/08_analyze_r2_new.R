rm(list=ls(all=TRUE))
Sys.setenv(LANG = "en")

# Working directory
setwd("E:/Manuscripts/2_KI_ecuador")

library(betareg)
library(car)
library(glmnet)
library(emmeans)

## ============================================================================================================ ##
## Analzye R^2


#--------------
## Load data ##
#--------------

r2_results <- read.csv("Data/Models_R2.csv", sep=";", row.names = NULL)

# Order Diversity: TD < FD < PD
r2_results$Diversity <- factor(r2_results$Diversity, levels = c("TD", "FD", "PD"), ordered = TRUE)

# Change q (Hill number) to factor
r2_results$q <- factor(r2_results$q, levels = c(0, 1, 2))

r2_results$Threshold <- factor(r2_results$Threshold, levels = c(0.5, 0.9))

# Add Model_Scope (global vs targeted)
r2_results$Model_Scope <- ifelse(r2_results$Model == "BirdNET", "global", "local")
r2_results$Model_Scope <- factor(r2_results$Model_Scope, levels = c("global", "local"))


# Fit beta regression model (Model Scope)
model_beta_scope <- betareg(R2 ~ Threshold + Model_Scope + Diversity + q + Species_identified, data = r2_results)


model_sum <- summary(model_beta_scope)

# Calculate VIF
vif(model_beta_scope)


# Extract coefficients table for the mean model
coef_table <- as.data.frame(model_sum$coefficients$mean)

# Ensure columns are numeric before rounding
coef_table$Estimate <- as.numeric(coef_table$Estimate)
coef_table$`Std. Error` <- as.numeric(coef_table$`Std. Error`)
coef_table$`z value` <- as.numeric(coef_table$`z value`)
coef_table$`Pr(>|z|)` <- as.numeric(coef_table$`Pr(>|z|)`)

# Round values
coef_table$Estimate <- round(coef_table$Estimate, 3)
coef_table$`Std. Error` <- round(coef_table$`Std. Error`, 3)
coef_table$`z value` <- round(coef_table$`z value`, 3)
coef_table$`Pr(>|z|)` <- round(coef_table$`Pr(>|z|)`, 3)

write.csv(coef_table, "Data/beta_model_table.csv", row.names = FALSE)
