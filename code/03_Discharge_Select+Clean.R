## 03_Discharge_Select+Clean.R
# Select preferred gages for visualization.
# Includes gap-filling Garden City gage with Dodge City.

source(file.path("code", "paths+packages.R"))

# load gages and data
df_gages <- read_xlsx(file.path("data", "ArkRiverGages.xlsx"))
df_yr <- read_csv(file.path("data", "Discharge_Raw_All_Yearly.csv")) |> 
  subset(prc_data > 0.9)

# gage choice
gages_final <- c("USGS-07138000", "USGS-07139000", "USGS-07141300", "USGS-07144300")

# step 1: gap-fill Garden City gage with Dodge City
df_gc.dc <- 
  df_yr |> 
  subset(GageID %in% c("USGS-07139000", "USGS-07139500")) |>  # GC = 07139000, DC = 07139500
  select(-prc_data) |> 
  pivot_wider(id_cols = "Year", names_from = "GageID", values_from = "Q_cfs_mean") |> 
  subset(Year > 1920)

ggplot(df_gc.dc, aes(x = `USGS-07139500`, y = `USGS-07139000`)) +
  geom_abline(intercept = 0, slope = 1) +
  geom_point() +
  stat_smooth(method = "lm")

gc <- df_gc.dc$`USGS-07139000`
dc <- df_gc.dc$`USGS-07139500`
year <- df_gc.dc$Year
lm_gc.dc <- lm(gc ~ dc + year)
summary(lm_gc.dc)

# predict
missing_gc <- which(is.na(gc))
df_new <- data.frame(dc = dc[missing_gc],
                     year = year[missing_gc])

df_new$gc <- predict(lm_gc.dc, newdata = df_new)
df_gc.dc$`USGS-07139000`[match(df_new$year, df_gc.dc$Year)] <- df_new$gc

ggplot(df_gc.dc, aes(x = `USGS-07139500`, y = `USGS-07139000`)) +
  geom_abline(intercept = 0, slope = 1) +
  geom_point() +
  stat_smooth(method = "lm")

df_gc_filled <- 
  df_gc.dc |> 
  mutate(GageID = "USGS-07139000",
         prc_data = NA) |> 
  dplyr::select(-`USGS-07139500`) |> 
  rename(Q_cfs_mean = `USGS-07139000`)

# put gap-filled data in with other gages
df_yr_plot <-
  df_yr |> 
  # select gages
  subset(GageID %in% gages_final) |> 
  # use gap-filled garden city
  subset(GageID != "USGS-07139000") |> 
  bind_rows(df_gc_filled) |> 
  left_join(df_gages[,c("Name", "Order_UpToDown", "GageID")], by = "GageID") |> 
  mutate(Title = paste0(str_pad(Order_UpToDown, width = 2, side = "left", pad = "0"), ": ", GageID, " (", Name, ")"))
  
# set minimal value
Q_min <- 0.1
df_yr_plot$Q_cfs_mean[df_yr_plot$Q_cfs_mean < Q_min] <- Q_min

ggplot(df_yr_plot, aes(x = Year, y = Title, fill = Q_cfs_mean)) +
  geom_tile() +
  scale_x_continuous(limits = c(1935, 2025), expand = c(0,0)) +
  scale_y_discrete(name = "Gage", limits = rev) +
  scale_fill_viridis_c(option = "H", direction = -1, transform = "log10") +
  theme(legend.position = "bottom") +
  labs(title = "Selected Arkansas River Gages in KS",
       subtitle = paste0("Upstream to downstream, min Q set to ", Q_min))

ggsave(file.path("figures", "03_Discharge_Plot_RibbonsSelected.png"),
       width = 20, height = 10, units = "in")


ggplot(df_yr_plot, aes(x = Year, y = Q_cfs_mean)) +
  geom_line() +
  geom_point() +
  facet_wrap(~Title, ncol = 1) +
  scale_x_continuous(limits = c(1935, 2025), expand = c(0,0)) +
  scale_y_log10() +
  labs(title = "Selected Arkansas River Gages in KS",
       subtitle = paste0("Upstream to downstream, min Q set to ", Q_min))

ggsave(file.path("figures", "03_Discharge_Plot_TimeseriesSelected.png"),
       width = 20, height = 10, units = "in")

## color palette comparisons
ggplot(df_yr_plot, aes(x = Year, y = Title, fill = Q_cfs_mean)) +
  geom_tile() +
  scale_x_continuous(limits = c(1935, 2025), expand = c(0,0)) +
  scale_y_discrete(name = "Gage", limits = rev) +
  scale_fill_viridis_c(option = "H", direction = -1, transform = "log10") +
  theme(legend.position = "bottom") +
  labs(title = "Selected Arkansas River Gages in KS",
       subtitle = paste0("Upstream to downstream, min Q set to ", Q_min))
ggsave(file.path("figures", "03_Discharge_Plot_RibbonsSelected_ViridisH.png"),
       width = 20, height = 10, units = "in")

ggplot(df_yr_plot, aes(x = Year, y = Title, fill = Q_cfs_mean)) +
  geom_tile() +
  scale_x_continuous(limits = c(1935, 2025), expand = c(0,0)) +
  scale_y_discrete(name = "Gage", limits = rev) +
  scale_fill_viridis_c(option = "C", direction = -1, transform = "log10") +
  theme(legend.position = "bottom") +
  labs(title = "Selected Arkansas River Gages in KS",
       subtitle = paste0("Upstream to downstream, min Q set to ", Q_min))
ggsave(file.path("figures", "03_Discharge_Plot_RibbonsSelected_ViridisC.png"),
       width = 20, height = 10, units = "in")

ggplot(df_yr_plot, aes(x = Year, y = Title, fill = Q_cfs_mean)) +
  geom_tile() +
  scale_x_continuous(limits = c(1935, 2025), expand = c(0,0)) +
  scale_y_discrete(name = "Gage", limits = rev) +
  scale_fill_viridis_c(option = "E", direction = -1, transform = "log10") +
  theme(legend.position = "bottom") +
  labs(title = "Selected Arkansas River Gages in KS",
       subtitle = paste0("Upstream to downstream, min Q set to ", Q_min))
ggsave(file.path("figures", "03_Discharge_Plot_RibbonsSelected_ViridisE.png"),
       width = 20, height = 10, units = "in")

ggplot(df_yr_plot, aes(x = Year, y = Title, fill = Q_cfs_mean)) +
  geom_tile() +
  scale_x_continuous(limits = c(1935, 2025), expand = c(0,0)) +
  scale_y_discrete(name = "Gage", limits = rev) +
  scale_fill_viridis_c(option = "F", direction = -1, transform = "log10") +
  theme(legend.position = "bottom") +
  labs(title = "Selected Arkansas River Gages in KS",
       subtitle = paste0("Upstream to downstream, min Q set to ", Q_min))
ggsave(file.path("figures", "03_Discharge_Plot_RibbonsSelected_ViridisF.png"),
       width = 20, height = 10, units = "in")

pal <- c("#bd0026", "#fd8d3c", "#ffeda0", "#41b6c4", "#253494")

ggplot(df_yr_plot, aes(x = Year, y = Title, fill = Q_cfs_mean)) +
  geom_tile() +
  scale_x_continuous(limits = c(1935, 2025), expand = c(0,0)) +
  scale_y_discrete(name = "Gage", limits = rev) +
  scale_fill_continuous(palette = pal, transform = "log10") +
  theme(legend.position = "bottom") +
  labs(title = "Selected Arkansas River Gages in KS",
       subtitle = paste0("Upstream to downstream, min Q set to ", Q_min))
ggsave(file.path("figures", "03_Discharge_Plot_RibbonsSelected_Custom.png"),
       width = 20, height = 10, units = "in")

## Option 1 from the meeting
# we can control:
#  - start and end year
#  - number of distinct colors
#  - color palette used
#  - how breaks are defined
#  - what gages to use
#  - aggregation (monthly, annual, etc)
year_start <- 1940
year_end <- 2025
n_colors <- 12
pal_custom <- c("#bd0026", "darkorange1", "yellow", "white", "#41b6c4", "#253494")

# proecssing
pal_interp <- colorRampPalette(pal_custom, space = "Lab", interpolate = "linear")
pal_n <- pal_interp(n_colors)
ramp_min <- min(df_yr_plot$Q_cfs_mean) # min: 0.1
ramp_max <- max(df_yr_plot$Q_cfs_mean) # max: 4020
color_breaks <- 10^seq(from = log10(ramp_min), to = log10(ramp_max), length.out = n_colors+1)

# binned
ggplot(df_yr_plot, aes(x = Year, y = Title, 
                       fill = cut(Q_cfs_mean, 
                                  breaks = color_breaks,
                                  include.lowest = TRUE)
                       )) +
  geom_tile() +
  scale_x_continuous(limits = c(year_start, year_end), expand = c(0,0)) +
  scale_y_discrete(name = "Gage", limits = rev) +
  scale_fill_manual(name = "Flow [cfs]", values = pal_n) +
  theme(legend.position = "bottom") +
  labs(title = "Selected Arkansas River Gages in KS",
       subtitle = "Upstream to downstream, binned")
ggsave(file.path("figures", "03_Discharge_Plot_RibbonsSelected_CustomBinned.png"),
       width = 20, height = 10, units = "in")