#SETUP
library(tidyverse)
library(ggplot2)
library(cowplot)
library(egg)

#palette

custom_blues <- c("#FFFAEC", "#D9EAD3", "#C8E8E6", "#99D7D1", "#72C3BA")
custom_oranges <- c("#FEE38D", "#FFCA65", "#F9BE3C", "#E4A335", "#D49D2F", "#D47628")


if (!dir.exists("figures")) dir.create("figures")

full_sample_results <- readRDS("data/m5-12_figures_df.rds")

# Total Housing Units by Time and Frequency
unit_df_low <- full_sample_results %>% 
  filter(Outcome == "Total Housing Units", Level == "Low Frequency", Group!="overall")
unit_df_low$Group <- as.numeric(unit_df_low$Group)
unit_df_low_sig <- unit_df_low %>% filter(`p-val`<0.05)

glimpse(unit_df_low)
glimpse(unit_df_low_sig)

unit_plot_low <- ggplot(unit_df_low, aes(x=Group, y=Coeff))+
  geom_hline(yintercept = 0, color="#808080")+
  geom_errorbar(aes(ymax=`97.5%`, ymin=`2.5%`), width=0.1, color=custom_blues[5], linewidth=1)+
  geom_point(color=custom_blues[5], size=3)+
  geom_errorbar(data=unit_df_low_sig, aes(ymax=`97.5%`, ymin=`2.5%`), width=0.1, color=custom_oranges[6], size=1)+
  geom_point(data=unit_df_low_sig, color=custom_oranges[6], size=3)+
  theme_light()+
  ylim(c(-300, 150))+
  labs(y="Change in Total # of Units", x="# of decades after event")+
  ggtitle("1 Tornado Event")+
  theme(panel.grid.major.x = element_blank(), panel.grid.minor.x = element_blank(), 
        axis.title = element_text(size=12), title = element_text(size=14))

unit_plot_low

unit_plot_low <- set_panel_size(unit_plot_low, width  = unit(2.5, "in"),  height = unit(2.5, "in"))

ggsave(unit_plot_low, height = 3.5, width = 3.5, units = "in", device=png, filename="figures/timeseries_units_lowfreq.png")

unit_df_high <- full_sample_results %>% 
  filter(Outcome == "Total Housing Units", Level == "High Frequency", Group!="overall")
unit_df_high$Group <- as.numeric(unit_df_high$Group)
unit_df_high_sig <- unit_df_high %>% filter(`p-val`<0.05)

glimpse(unit_df_high)
glimpse(unit_df_high_sig)

unit_plot_high <- ggplot(unit_df_high, aes(x=Group, y=Coeff))+
  geom_hline(yintercept = 0, color="#808080")+
  geom_errorbar(aes(ymax=`97.5%`, ymin=`2.5%`), width=0.1, color=custom_blues[5], linewidth=1)+
  geom_point(color=custom_blues[5], size=3)+
  geom_errorbar(data=unit_df_high_sig, aes(ymax=`97.5%`, ymin=`2.5%`), width=0.1, color=custom_oranges[6], size=1)+
  geom_point(data=unit_df_high_sig, color=custom_oranges[6], size=3)+
  theme_light()+
  ylim(c(-300, 150))+
  labs(y="Change in Total # of Units", x="# of decades after event")+
  ggtitle("2+ Tornado Events")+
  theme(panel.grid.major.x = element_blank(), panel.grid.minor.x = element_blank(), 
        axis.title = element_text(size=12), title = element_text(size=14))

unit_plot_high

unit_plot_high <- set_panel_size(unit_plot_high, width  = unit(2.5, "in"),  height = unit(2.5, "in"))

ggsave(unit_plot_high, height = 3.5, width = 3.5, units = "in", device=png, filename="figures/timeseries_units_highfreq.png")
