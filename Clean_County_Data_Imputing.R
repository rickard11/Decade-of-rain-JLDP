##Import libraries
library(tidyr)
library(dplyr)
library(tidyverse)
library(broom)
library(writexl)
##Import County Data
folder_path <- "Data/County Rain/"
files <- list.files(folder_path, pattern = "\\.csv$", full.names = TRUE)
get_County_name <- function(filename) {
  name <- basename(filename)
  name <- str_remove(name, ".csv")
  return(name)}
County_data <- files %>%
  set_names(map_chr(., get_County_name)) %>%
  map(~read_csv(.x,skip=9, col_select = 1:7, show_col_types = FALSE))



#Transform each item out of the list to a date format
df_list <- purrr::map(County_data, ~ dplyr::mutate(.x, Date = as.Date(paste0(year,"-",month,"-",day), format = "%Y-%m-%d")))
#Transorm Date to a sequenced list
df_list_filled <- map(df_list, ~ .x %>%
                        complete(Date = seq(min(Date, na.rm = TRUE),max(Date, na.rm = TRUE), by = "day")))

#Change name of rain column to include site name
df_list_filled <- imap(df_list_filled, ~ {.x %>%
    rename(!!paste0(.y, "_Rain") := `daily rain`)})

rain_data <- map_dfr(files, ~ read_csv(.x, skip=9,col_select = 1:7, show_col_types = FALSE) %>%
                       mutate(Name = get_County_name(.x)))

rain_data$Date<- as.Date(paste0(rain_data$year,"-",rain_data$month,"-",rain_data$day), format = "%Y-%m-%d")

rain_wide <- rain_data %>%
  select(Date, Name, `daily rain`) %>%
  pivot_wider(names_from = Name, values_from = `daily rain`)

#Merge in Tinta data with Na for 0 days to match county format


##Import Dendra Data
Dendra<-read.csv("Data/Dendra/dendra-all.csv")
colnames(Dendra) <- gsub("Dangermond_", "", colnames(Dendra))
colnames(Dendra) <- gsub(".Rainfall.mm", "", colnames(Dendra))
Dendra$Time<-as.POSIXct(Dendra$Time,format="%Y-%m-%d %H:%M:%S")
Dendra_clean <- Dendra %>%
  mutate( across(where(is.numeric),  ~ ifelse(.x < 0 | .x > 1000, NA, .x / 25.4)))
##Convert Dendra data to County data daily format (8am-8am)
Dendra_clean <-Dendra_clean %>%
  mutate( Date_Time = ymd_hms(Time),
          water_day = as.Date(Date_Time + hours(16)))

Dendra_daily_8am <- Dendra_clean %>%
  group_by(water_day) %>%
  summarise(across(where(is.numeric), ~ if (any(is.na(.x))) NA_real_ else sum(.x)))

#starting with Tinta Only- want at least oaks, tinta nad army camp
TAO_Daily<-Dendra_daily_8am[,c(1,2,11,16)]
TAO_Daily$Tinta<-ifelse(TAO_Daily$Tinta==0,NA,TAO_Daily$Tinta)

TAO_Daily<-TAO_Daily %>% 
  mutate(across(where(is.numeric), ~ ifelse(.x == 0, NA, .x)))


colnames(TAO_Daily)[1]<-"Date"
County_TAO_rain<-merge(TAO_Daily,rain_wide,by="Date")
##Create table of regression for each county station

cor_mat <- County_TAO_rain %>%
  select(-Date) %>%
  cor(use = "pairwise.complete.obs")

cor_long <- as_tibble(cor_mat, rownames = "station_x") %>%
  pivot_longer(-station_x, names_to = "station_y", values_to = "r")

cor_long <- cor_long %>%
  filter(station_x != station_y)

top3_cor <- cor_long %>%
  group_by(station_x) %>%
  slice_max(order_by = r, n = 3, with_ties = FALSE) %>%
  ungroup()

##Create table of regression for each mlr group possible
County_rain<-rain_wide
#get yearly combinations

County_rain$year<-format(County_rain$Date,format="%Y",)
yearly_county <- County_rain %>%
  group_by(year) %>%summarise(across(where(is.numeric),
      ~ if (all(is.na(.x))) NA_real_ else sum(.x, na.rm = TRUE)),
    .groups = "drop")

station_names <- names(yearly_county[,2:7])  # assuming wide format (one column per station)

combos <- combn(station_names, 2, simplify = FALSE)

##Compare the mlr and slr goodness of fit.
##Choose which I will use
##Merge County datasets sos each site is a column
##Ifelse statement to identify which regression I should use
##Should I set intercept to 0?/ if not ignor on 0 rain days
##Coalese through list of regression options.. Or maybe just use prior ifelse statement to to r what to do
##Make new columns to list r2 and regression equasion used
##Compute the margin of error
##Export daily dataset
##make r markdown to describe and plot data
##export yearly data
##PUSH
##Document in google drive















































































