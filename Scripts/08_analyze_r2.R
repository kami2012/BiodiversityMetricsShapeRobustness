rm(list=ls(all=TRUE))
Sys.setenv(LANG = "en")

# Working directory
setwd("E:/Manuscripts/2_KI_ecuador")

library(betareg)
library(car)
library(glmnet)
library(emmeans)
library(knitr)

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
r2_results$Model_Scope <- ifelse(r2_results$Model == "BirdNET", "global", "targeted")
r2_results$Model_Scope <- factor(r2_results$Model_Scope, levels = c("global", "targeted"))


# Fit beta regression model (Model Scope)
model_beta_scope <- betareg(R2 ~ Threshold + Model_Scope + Diversity + q + Species_identified, data = r2_results)


model_sum <- summary(model_beta_scope)

# Calculate VIF
vif(model_beta_scope)


# Extract coefficients table for the mean model
coef_table <- as.data.frame(model_sum$coefficients$mean)

# Rename columns for clarity
colnames(coef_table) <- c("Estimate", "Std.Error", "z value", "Pr(>|z|)")

# Add significance stars based on p-values
coef_table$Significance <- cut(coef_table$`Pr(>|z|)`, breaks = c(-Inf, 0.001, 0.01, 0.05, Inf), 
                               labels = c("***", "**", "*", ""), right = TRUE)

# Add predictor names as a column
coef_table$Predictor <- rownames(coef_table)
rownames(coef_table) <- NULL

# Reorder columns
coef_table <- coef_table[, c("Predictor", "Estimate", "Std.Error", "z value", "Pr(>|z|)", "Significance")]

# Print table as markdown
kable(coef_table, digits = c(NA, 3, 3, 3, 5))





