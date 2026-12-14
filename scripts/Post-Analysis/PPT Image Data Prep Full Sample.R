#SETUP
library(tidyverse)

m1_value_time <- readRDS("results/m1expRESULTS.RDS")
m1_value_grp <- readRDS("results/m1grpRESULTS.RDS")
m1_value_time <- m1_value_time %>%
  rename(Group = `Time Period`)

m1_results <- rbind(m1_value_grp, m1_value_time)
m1_results <- m1_results %>%
  filter(Group %in% c("overall", "-2", "-1", "0", "1", "2"))

m1_results$Outcome <- "Median Home Value"
m1_results$Level <- "Full Sample"
m1_results <- m1_results  %>%
  select(c("Outcome", "Level", "Group", "Estimate", "Lower", "Upper", "p"))

m2_rent_time <- readRDS("results/m2expRESULTS.RDS")
m2_rent_grp <- readRDS("results/m2grpRESULTS.RDS")
m2_rent_time <- m2_rent_time %>%
  rename(Group = `Time Period`)

m2_results <- rbind(m2_rent_grp, m2_rent_time)
m2_results <- m2_results %>%
  filter(Group %in% c("overall", "-2", "-1", "0", "1", "2"))

m2_results$Outcome <- "Median Rent"
m2_results$Level <- "Full Sample"
m2_results <- m2_results  %>%
  select(c("Outcome", "Level", "Group", "Estimate", "Lower", "Upper", "p"))

full_sample_results <- as.data.frame(rbind(m1_results, m2_results))

glimpse(full_sample_results)
full_sample_results$Estimate <- as.numeric(full_sample_results$Estimate)
full_sample_results$Lower <- as.numeric(full_sample_results$Lower)
full_sample_results$Upper <- as.numeric(full_sample_results$Upper)
full_sample_results$p <- as.numeric(full_sample_results$p)

saveRDS(full_sample_results, file = "data/m1-2_figures_df.rds")
