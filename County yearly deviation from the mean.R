##Import libraries
library(tidyr)
library(dplyr)
library(tidyverse)
library(broom)
library(writexl)
library(dataRetrieval)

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

#Transform each item out of the list
df_list <- purrr::map(County_data, ~ dplyr::mutate(.x, Date = as.Date(paste0(year,"-",month,"-",day), format = "%Y-%m-%d")))
#Transorm Date to a sequenced list
df_list_filled <- map(df_list, ~ .x %>%
                        complete(Date = seq(min(Date, na.rm = TRUE),max(Date, na.rm = TRUE), by = "day")))

df_list_filled <- imap(df_list_filled, ~ {.x %>%
    rename(!!paste0(.y, "_Rain") := `daily rain`)})

rain_data <- map_dfr(files, ~ read_csv(.x, skip=9,col_select = 1:7, show_col_types = FALSE) %>%
                       mutate(Name = get_County_name(.x)))

rain_data$Date<- as.Date(paste0(rain_data$year,"-",rain_data$month,"-",rain_data$day), format = "%Y-%m-%d")
rain_data_yr<-rain_data[,c(2,6,8)]

yr_rain<- rain_data %>% 
  group_by(`water year`,Name) %>% 
  summarise(Yrly_rain = sum(`daily rain`))

yr_rain[yr_rain == 0] <- NA
yr_rain<-yr_rain[yr_rain$`water year`>="1947",]

ggplot(yr_rain, aes(x = factor(`water year`), y = Yrly_rain)) +
  geom_boxplot(fill = "lightblue",alpha=0.1) +
  geom_jitter(aes(color = Name), alpha = 0.5) +                
  labs(x = "Water Year", y = "Yearly Rainfall", color = "Source") +
  theme_minimal()



##Now going to try the cumulative deviate from the mean from 1980-2025 for RSJ, Sal, and Lompoc city hall
##Then do 10`0-2025 with JB, Hollister ranch and part of point conceptioon added in. 















