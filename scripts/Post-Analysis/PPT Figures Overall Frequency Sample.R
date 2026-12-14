#SETUP
library(tidyverse)
library(ggplot2)
library(cowplot)
library(egg)

#palette

custom_blues <- c("#FFFAEC", "#D9EAD3", "#C8E8E6", "#99D7D1", "#72C3BA")
custom_oranges <- c("#FEE38D", "#FFCA65", "#F9BE3C", "#E4A335", "#D49D2F", "#D47628")


if (!dir.exists("figures")) dir.create("figures")

full_sample_results <- readRDS("data/m3-6_figures_df.rds")

# Overall Results by Frequency

val_df <- full_sample_results %>% 
  filter(Outcome == "Median Home Value", Group=="overall")
val_df$Level <- ifelse(val_df$Level == "High Frequency", "2+ Events", 
                        ifelse(val_df$Level == "Low Frequency", "1 Event", NA))
val_df_sig <- val_df %>% filter(p<0.05)

glimpse(val_df)
glimpse(val_df_sig)

val_plot <- ggplot(val_df, aes(x=Level, y=Estimate))+
  geom_hline(yintercept = 0, color="#808080")+
  geom_errorbar(aes(ymax=Upper, ymin=Lower), width=0.1, color=custom_blues[5], linewidth=1)+
  geom_point(color=custom_blues[5], size=3)+
  geom_errorbar(data=val_df_sig, aes(ymax=Upper, ymin=Lower), width=0.1, color=custom_oranges[6], size=1)+
  geom_point(data=val_df_sig, color=custom_oranges[6], size=3)+
  theme_light()+
  ylim(c(-20000, 20000))+
  labs(y="Change in Median Home Value", x="Frequency of Events")+
  ggtitle("Frequency")+
  theme(panel.grid.major.x = element_blank(), panel.grid.minor.x = element_blank(), 
        axis.title = element_text(size=12), title = element_text(size=14))

val_plot

val_plot <- set_panel_size(val_plot, width  = unit(1.75, "in"),  height = unit(2.5, "in"))

ggsave(val_plot, height = 3.5, width = 2.5, units = "in", device=png, filename="figures/overall_val_freq.png")




rent_df <- full_sample_results %>% 
  filter(Outcome == "Median Rent", Group=="overall")
rent_df$Level <- ifelse(rent_df$Level == "High Frequency", "2+ Events", 
                        ifelse(rent_df$Level == "Low Frequency", "1 Event", NA))
rent_df_sig <- rent_df %>% filter(p<0.05)

glimpse(rent_df)
glimpse(rent_df_sig)

rent_plot <- ggplot(rent_df, aes(x=Level, y=Estimate))+
  geom_hline(yintercept = 0, color="#808080")+
  geom_errorbar(aes(ymax=Upper, ymin=Lower), width=0.1, color=custom_blues[5], linewidth=1)+
  geom_point(color=custom_blues[5], size=3)+
  geom_errorbar(data=rent_df_sig, aes(ymax=Upper, ymin=Lower), width=0.1, color=custom_oranges[6], size=1)+
  geom_point(data=rent_df_sig, color=custom_oranges[6], size=3)+
  theme_light()+
  ylim(c(-75, 75))+
  labs(y="Change in Median Rent", x="Frequency of Events")+
  ggtitle("Frequency")+
  theme(panel.grid.major.x = element_blank(), panel.grid.minor.x = element_blank(), 
        axis.title = element_text(size=12), title = element_text(size=14))

rent_plot

rent_plot <- set_panel_size(rent_plot, width  = unit(1.75, "in"),  height = unit(2.5, "in"))

ggsave(rent_plot, height = 3.5, width = 2.5, units = "in", device=png, filename="figures/overall_rent_freq.png")


