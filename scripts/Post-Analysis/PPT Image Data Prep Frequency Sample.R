#SETUP
library(tidyverse)

m3_unit_time <- readRDS("results/m3expRESULTS.RDS")
m3_unit_grp <- readRDS("results/m3grpRESULTS.RDS")
m3_unit_time <- m3_unit_time %>%
  rename(Group = `Time Period`)

m3_results <- rbind(m3_unit_grp, m3_unit_time)
m3_results <- m3_results %>%
  filter(Group %in% c("overall", "-2", "-1", "0", "1", "2"))

m3_results$Outcome <- "Median Home Value"
m3_results$Level <- "Low Frequency"
m3_results <- m3_results  %>%
  select(c("Outcome", "Level", "Group", "Estimate", "Lower", "Upper", "p"))

m4_unit_time <- readRDS("results/m4expRESULTS.RDS")
m4_unit_grp <- readRDS("results/m4grpRESULTS.RDS")
m4_unit_time <- m4_unit_time %>%
  rename(Group = `Time Period`)

m4_results <- rbind(m4_unit_grp, m4_unit_time)
m4_results <- m4_results %>%
  filter(Group %in% c("overall", "-2", "-1", "0", "1", "2"))

m4_results$Outcome <- "Median Home Value"
m4_results$Level <- "High Frequency"
m4_results <- m4_results  %>%
  select(c("Outcome", "Level", "Group", "Estimate", "Lower", "Upper", "p"))

m5_unit_time <- readRDS("results/m5expRESULTS.RDS")
m5_unit_grp <- readRDS("results/m5grpRESULTS.RDS")
m5_unit_time <- m5_unit_time %>%
  rename(Group = `Time Period`)

m5_results <- rbind(m5_unit_grp, m5_unit_time)
m5_results <- m5_results %>%
  filter(Group %in% c("overall", "-2", "-1", "0", "1", "2"))


m5_results$Outcome <- "Median Rent"
m5_results$Level <- "Low Frequency"
m5_results <- m5_results  %>%
  select(c("Outcome", "Level", "Group", "Estimate", "Lower", "Upper", "p"))

m6_unit_time <- readRDS("results/m6expRESULTS.RDS")
m6_unit_grp <- readRDS("results/m6grpRESULTS.RDS")
m6_unit_time <- m6_unit_time %>%
  rename(Group = `Time Period`)

m6_results <- rbind(m6_unit_grp, m6_unit_time)
m6_results <- m6_results %>%
  filter(Group %in% c("overall", "-2", "-1", "0", "1", "2"))

m6_results$Outcome <- "Median Rent"
m6_results$Level <- "High Frequency"
m6_results <- m6_results  %>%
  select(c("Outcome", "Level", "Group", "Estimate", "Lower", "Upper", "p"))

full_sample_results <- as.data.frame(rbind(m3_results, m4_results, m5_results, m6_results))

glimpse(full_sample_results)
full_sample_results$Estimate <- as.numeric(full_sample_results$Estimate)
full_sample_results$Lower <- as.numeric(full_sample_results$Lower)
full_sample_results$Upper <- as.numeric(full_sample_results$Upper)
full_sample_results$p <- as.numeric(full_sample_results$p)

saveRDS(full_sample_results, file = "data/m3-6_figures_df.rds")
