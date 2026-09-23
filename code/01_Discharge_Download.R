## 01_Discharge_Download.R
# Download raw data for all gages on Ark River.

source(file.path("code", "paths+packages.R"))

# load gages
df_gages <- read_xlsx(file.path("data", "ArkRiverGages.xlsx"))

# download data - from beginning of record to user-determined end date
pCode <- "00060" # discharge
end.date <- "2025-12-31"

for (g in 1:length(df_gages$GageID)){
  #g <- 1
  
  # get data
  df_g <- read_waterdata_daily(monitoring_location_id = df_gages$GageID[g],
                               parameter_code = pCode,
                               time = c(df_gages$DailyStart[g], end.date))
  
  # compile
  if (g == 1){
    df_g_all <- df_g
  } else {
    df_g_all <- bind_rows(df_g_all, df_g)
  }
  
  
}

# tidy up
df_g_tidy <-
  df_g_all |> 
  st_drop_geometry() |> 
  dplyr::select(GageID = monitoring_location_id, Q = value, Q_unit = unit_of_measure, Date = time) |> 
  mutate(Year = year(Date), Month = month(Date))

# verify: everything in cfs? any NA values?
unique(df_g_tidy$Q_unit)
sum(is.na(df_g_tidy$Q))

# summarize to monthly and annual
df_mo <- 
  df_g_tidy |> 
  group_by(GageID, Year, Month) |> 
  summarize(Q_cfs_mean = mean(Q),
            n_data = n(),
            n_days = mean(days_in_month(Date)),
            prc_data = n_data/n_days)

df_yr <- 
  df_g_tidy |> 
  group_by(GageID, Year) |> 
  summarize(Q_cfs_mean = mean(Q),
            n_data = n(),
            n_days = yday(ymd(paste0(mean(Year), "-12-31"))),
            prc_data = n_data/n_days)

# save all data
df_g_tidy |> write_csv(file.path("data", "Discharge_Raw_All_Daily.csv"))
df_mo |> dplyr::select(GageID, Year, Month, Q_cfs_mean, prc_data) |> write_csv(file.path("data", "Discharge_Raw_All_Monthly.csv"))
df_yr |> dplyr::select(GageID, Year, Q_cfs_mean, prc_data) |> write_csv(file.path("data", "Discharge_Raw_All_Yearly.csv"))