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

# Median Home Value by Time and Frequency
val_df_low <- full_sample_results %>% 
  filter(Outcome == "Median Home Value", Level == "Low Frequency", Group!="overall")
val_df_low$Group <- as.numeric(val_df_low$Group)
val_df_low_sig <- val_df_low %>% filter(p<0.05)

glimpse(val_df_low)
glimpse(val_df_low_sig)

val_plot_low <- ggplot(val_df_low, aes(x=Group, y=Estimate))+
  geom_hline(yintercept = 0, color="#808080")+
  geom_errorbar(aes(ymax=Upper, ymin=Lower), width=0.1, color=custom_blues[5], linewidth=1)+
  geom_point(color=custom_blues[5], size=3)+
  geom_errorbar(data=val_df_low_sig, aes(ymax=Upper, ymin=Lower), width=0.1, color=custom_oranges[6], size=1)+
  geom_point(data=val_df_low_sig, color=custom_oranges[6], size=3)+
  theme_light()+
  ylim(c(-30000, 30000))+
  labs(y="Change in Median Home Value", x="# of decades after event")+
  ggtitle("1 Tornado Event")+
  theme(panel.grid.major.x = element_blank(), panel.grid.minor.x = element_blank(), 
        axis.title = element_text(size=12), title = element_text(size=14))

val_plot_low

val_plot_low <- set_panel_size(val_plot_low, width  = unit(2.5, "in"),  height = unit(2.5, "in"))

ggsave(val_plot_low, height = 3.5, width = 3.5, units = "in", device=png, filename="figures/timeseries_val_lowfreq.png")

val_df_high <- full_sample_results %>% 
  filter(Outcome == "Median Home Value", Level == "High Frequency", Group!="overall")
val_df_high$Group <- as.numeric(val_df_high$Group)
val_df_high_sig <- val_df_high %>% filter(p<0.05)

glimpse(val_df_high)
glimpse(val_df_high_sig)

val_plot_high <- ggplot(val_df_high, aes(x=Group, y=Estimate))+
  geom_hline(yintercept = 0, color="#808080")+
  geom_errorbar(aes(ymax=Upper, ymin=Lower), width=0.1, color=custom_blues[5], linewidth=1)+
  geom_point(color=custom_blues[5], size=3)+
  geom_errorbar(data=val_df_high_sig, aes(ymax=Upper, ymin=Lower), width=0.1, color=custom_oranges[6], size=1)+
  geom_point(data=val_df_high_sig, color=custom_oranges[6], size=3)+
  theme_light()+
  ylim(c(-30000, 30000))+
  labs(y="Change in Median Home Value", x="# of decades after event")+
  ggtitle("2+ Tornado Events")+
  theme(panel.grid.major.x = element_blank(), panel.grid.minor.x = element_blank(), 
        axis.title = element_text(size=12), title = element_text(size=14))

val_plot_high

val_plot_high <- set_panel_size(val_plot_high, width  = unit(2.5, "in"),  height = unit(2.5, "in"))

ggsave(val_plot_high, height = 3.5, width = 3.5, units = "in", device=png, filename="figures/timeseries_val_highfreq.png")



# Median Home Value by Time and Frequency
rent_df_low <- full_sample_results %>% 
  filter(Outcome == "Median Rent", Level == "Low Frequency", Group!="overall")
rent_df_low$Group <- as.numeric(rent_df_low$Group)
rent_df_low_sig <- rent_df_low %>% filter(p<0.05)

glimpse(rent_df_low)
glimpse(rent_df_low_sig)

rent_plot_low <- ggplot(rent_df_low, aes(x=Group, y=Estimate))+
  geom_hline(yintercept = 0, color="#808080")+
  geom_errorbar(aes(ymax=Upper, ymin=Lower), width=0.1, color=custom_blues[5], linewidth=1)+
  geom_point(color=custom_blues[5], size=3)+
  geom_errorbar(data=rent_df_low_sig, aes(ymax=Upper, ymin=Lower), width=0.1, color=custom_oranges[6], size=1)+
  geom_point(data=rent_df_low_sig, color=custom_oranges[6], size=3)+
  theme_light()+
  ylim(c(-100, 100))+
  labs(y="Change in Median Rent", x="# of decades after event")+
  ggtitle("1 Tornado Event")+
  theme(panel.grid.major.x = element_blank(), panel.grid.minor.x = element_blank(), 
        axis.title = element_text(size=12), title = element_text(size=14))

rent_plot_low

rent_plot_low <- set_panel_size(rent_plot_low, width  = unit(2.5, "in"),  height = unit(2.5, "in"))

ggsave(rent_plot_low, height = 3.5, width = 3.5, units = "in", device=png, filename="figures/timeseries_rent_lowfreq.png")

rent_df_high <- full_sample_results %>% 
  filter(Outcome == "Median Rent", Level == "High Frequency", Group!="overall")
rent_df_high$Group <- as.numeric(rent_df_high$Group)
rent_df_high_sig <- rent_df_high %>% filter(p<0.05)

glimpse(rent_df_high)
glimpse(rent_df_high_sig)

rent_plot_high <- ggplot(rent_df_high, aes(x=Group, y=Estimate))+
  geom_hline(yintercept = 0, color="#808080")+
  geom_errorbar(aes(ymax=Upper, ymin=Lower), width=0.1, color=custom_blues[5], linewidth=1)+
  geom_point(color=custom_blues[5], size=3)+
  geom_errorbar(data=rent_df_high_sig, aes(ymax=Upper, ymin=Lower), width=0.1, color=custom_oranges[6], size=1)+
  geom_point(data=rent_df_high_sig, color=custom_oranges[6], size=3)+
  theme_light()+
  ylim(c(-100, 100))+
  labs(y="Change in Median Rent", x="# of decades after event")+
  ggtitle("2+ Tornado Events")+
  theme(panel.grid.major.x = element_blank(), panel.grid.minor.x = element_blank(), 
        axis.title = element_text(size=12), title = element_text(size=14))

rent_plot_high

rent_plot_high <- set_panel_size(rent_plot_high, width  = unit(2.5, "in"),  height = unit(2.5, "in"))

ggsave(rent_plot_high, height = 3.5, width = 3.5, units = "in", device=png, filename="figures/timeseries_rent_highfreq.png")

