Dendra<-read.csv("Data/Dendra/dendra-all.csv")
colnames(Dendra) <- gsub("Dangermond_", "", colnames(Dendra))
colnames(Dendra) <- gsub(".Rainfall.mm", "", colnames(Dendra))
Dendra$Time<-as.POSIXct(Dendra$Time,format="%Y-%m-%d %H:%M:%S")
Dendra_clean <- Dendra %>%
  mutate( across(where(is.numeric),  ~ ifelse(.x < 0 | .x > 1000, NA, .x / 25.4)))

Dendra_clean <-Dendra_clean %>%
  mutate( Date_Time = ymd_hms(Time),
    water_day = as.Date(Date_Time - hours(8)))

Dendra_daily_8am <- Dendra_clean %>%
  group_by(water_day) %>%
  summarise(across(where(is.numeric),
      ~ if (any(is.na(.x))) NA_real_ else sum(.x)),
    .groups = "drop")
################################################################################
## Correlation coefficients##
  
rain_filtered <- Dendra_daily_8am %>%
  filter(rowSums(across(-water_day, ~ .x > 0.01), na.rm = TRUE) > 0)

cor_mat <- rain_filtered %>%
  select(-water_day) %>%
  cor(use = "pairwise.complete.obs")

cor_long <- as_tibble(cor_mat, rownames = "station_x") %>%
  pivot_longer(-station_x, names_to = "station_y", values_to = "r")

cor_long <- cor_long %>%
  filter(station_x != station_y)

top3_cor <- cor_long %>%
  group_by(station_x) %>%
  slice_max(order_by = r, n = 3, with_ties = FALSE) %>%
  ungroup()

################################################################################
## Need to decde if I want to do full imputing like i did with ranchbot data or not.