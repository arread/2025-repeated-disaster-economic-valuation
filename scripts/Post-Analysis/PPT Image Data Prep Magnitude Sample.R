#SETUP
library(tidyverse)

m7_unit_time <- readRDS("results/m7expRESULTS.RDS")
m7_unit_grp <- readRDS("results/m7grpRESULTS.RDS")
m7_unit_time <- m7_unit_time%>%
  rename(Group = `Time Period`)
m7_results <- rbind(m7_unit_grp, m7_unit_time)
m7_results <- m7_results %>%
  filter(Group %in% c("overall", "-2", "-1", "0", "1", "2"))

m7_results$Outcome <- "Median Home Value"
m7_results$Level <- "EF2"
m7_results <- m7_results  %>%
  select(c("Outcome", "Level", "Group", "Estimate", "Lower", "Upper", "p"))

m8_unit_time <- readRDS("results/m8expRESULTS.RDS")
m8_unit_grp <- readRDS("results/m8grpRESULTS.RDS")
m8_unit_time <- m8_unit_time %>%
  rename(Group = `Time Period`)
m8_results <- rbind(m8_unit_grp, m8_unit_time)
m8_results <- m8_results %>%
  filter(Group %in% c("overall", "-2", "-1", "0", "1", "2"))

m8_results$Outcome <- "Median Home Value"
m8_results$Level <- "EF3"
m8_results <- m8_results  %>%
  select(c("Outcome", "Level", "Group", "Estimate", "Lower", "Upper", "p"))

m9_unit_time <- readRDS("results/m9expRESULTS.RDS")
m9_unit_grp <- readRDS("results/m9grpRESULTS.RDS")
m9_unit_time <- m9_unit_time %>%
  rename(Group = `Time Period`)
m9_results <- rbind(m9_unit_grp, m9_unit_time)
m9_results <- m9_results %>%
  filter(Group %in% c("overall", "-2", "-1", "0", "1", "2"))

m9_results$Outcome <- "Median Home Value"
m9_results$Level <- "EF4/5"
m9_results <- m9_results  %>%
  select(c("Outcome", "Level", "Group", "Estimate", "Lower", "Upper", "p"))

m10_unit_time <- readRDS("results/m10expRESULTS.RDS")
m10_unit_grp <- readRDS("results/m10grpRESULTS.RDS")
m10_unit_time <- m10_unit_time %>%
  rename(Group = `Time Period`)
m10_results <- rbind(m10_unit_grp, m10_unit_time)
m10_results <- m10_results %>%
  filter(Group %in% c("overall", "-2", "-1", "0", "1", "2"))

m10_results$Outcome <- "Median Rent"
m10_results$Level <- "EF2"
m10_results <- m10_results  %>%
  select(c("Outcome", "Level", "Group", "Estimate", "Lower", "Upper", "p"))

m11_unit_time <- readRDS("results/m11expRESULTS.RDS")
m11_unit_grp <- readRDS("results/m11grpRESULTS.RDS")
m11_unit_time <- m11_unit_time %>%
  rename(Group = `Time Period`)
m11_results <- rbind(m11_unit_grp, m11_unit_time)
m11_results <- m11_results %>%
  filter(Group %in% c("overall", "-2", "-1", "0", "1", "2"))

m11_results$Outcome <- "Median Rent"
m11_results$Level <- "EF3"
m11_results <- m11_results  %>%
  select(c("Outcome", "Level", "Group", "Estimate", "Lower", "Upper", "p"))

m12_unit_time <- readRDS("results/m12expRESULTS.RDS")
m12_unit_grp <- readRDS("results/m12grpRESULTS.RDS")
m12_unit_time <- m12_unit_time %>%
  rename(Group = `Time Period`)
m12_results <- rbind(m12_unit_grp, m12_unit_time)
m12_results <- m12_results %>%
  filter(Group %in% c("overall", "-2", "-1", "0", "1", "2"))

m12_results$Outcome <- "Median Rent"
m12_results$Level <- "EF4/5"
m12_results <- m12_results  %>%
  select(c("Outcome", "Level", "Group", "Estimate", "Lower", "Upper", "p"))

full_sample_results <- as.data.frame(rbind(m7_results, m8_results, m9_results,
                                           m10_results, m11_results, m12_results))

glimpse(full_sample_results)
full_sample_results$Estimate <- as.numeric(full_sample_results$Estimate)
full_sample_results$Lower <- as.numeric(full_sample_results$Lower)
full_sample_results$Upper <- as.numeric(full_sample_results$Upper)
full_sample_results$p <- as.numeric(full_sample_results$p)

saveRDS(full_sample_results, file = "data/m7-12_figures_df.rds")
