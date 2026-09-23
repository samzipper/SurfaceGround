## 02_Discharge_Plot.R
# Plot data for all gages on Ark River.

source(file.path("code", "paths+packages.R"))

# load gages and data
df_gages <- read_xlsx(file.path("data", "ArkRiverGages.xlsx"))
df_d <- read_csv(file.path("data", "Discharge_Raw_All_Daily.csv"))
df_mo <- read_csv(file.path("data", "Discharge_Raw_All_Monthly.csv"))
df_yr <- read_csv(file.path("data", "Discharge_Raw_All_Yearly.csv"))

## plot all gages, upstream to downstream, annual
df_yr_plot <- 
  df_yr |> 
  subset(prc_data > 0.9) |> 
  left_join(df_gages[,c("Name", "Order_UpToDown", "GageID")], by = "GageID") |> 
  mutate(Title = paste0(str_pad(Order_UpToDown, width = 2, side = "left", pad = "0"), ": ", GageID, " (", Name, ")"))

# set minimal value
Q_min <- 0.1
df_yr_plot$Q_cfs_mean[df_yr_plot$Q_cfs_mean < Q_min] <- Q_min

ggplot(df_yr_plot, aes(x = Year, y = Title, fill = Q_cfs_mean)) +
  geom_tile() +
  scale_y_discrete(name = "Gage", limits = rev) +
  scale_fill_viridis_c(option = "H", direction = -1, transform = "log10") +
  theme(legend.position = "bottom") +
  labs(title = "Arkansas River Gages in KS, CO state line to OK state line",
       subtitle = paste0("Upstream to downstream, min Q set to ", Q_min))

ggsave(file.path("figures", "02_Discharge_Plot_RibbonsAll.png"),
       width = 20, height = 10, units = "in")
