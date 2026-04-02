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

rain_wide <- rain_data %>%
  select(Date, Name, `daily rain`) %>%
  pivot_wider(names_from = Name, values_from = `daily rain`)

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
TA<-Dendra_daily_8am[,c(1,2,16)]
colnames(TA)[1]<-"Date"
#starting with Tinta,Army camp and Oaks stations with county estimates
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

##Create table of regression for each mlr group possible
County_TAO_rain<-County_TAO_rain[,c(1,2,4,6,9,10)]

#Jalama beach #1, Rancho san Julian #2, Salsipuedes #3.
#Make a new table with my regression options for Tinta and Army Camp

pairs_all <- expand_grid(
  station_x = names(County_TAO_rain)[-1],
  station_y = names(County_TAO_rain)[-1]) %>%
  filter(station_x != station_y)

rain_filtered <- County_TAO_rain %>%
  filter(rowSums(across(-Date, ~ .x >1), na.rm = TRUE) > 0)

regression_table_2 <- pairs_all %>%
  mutate(model = map2(station_x, station_y, ~ {
    x <- rain_filtered[[.x]]
    y <- rain_filtered[[.y]]
    
    df_pair <- tibble(x = x, y = y) %>% drop_na()
    if (nrow(df_pair) < 5) return(NULL)
    
    lm(y ~ 0 + x, data = df_pair)   # 👈 force intercept = 0
  })) %>%
  filter(!map_lgl(model, is.null)) %>%
  mutate(
    slope = map_dbl(model, ~ coef(.x)[1]),   # 👈 slope is now first coef
    intercept = 0,   
    rmse = map_dbl(model, ~ sqrt(mean(residuals(.x)^2))), # 👈 fixed
    r = map2_dbl(station_x, station_y,
                 ~ cor(rain_filtered[[.x]], rain_filtered[[.y]],
                       use = "complete.obs")),
    r2 = map_dbl(model, ~ summary(.x)$r.squared),
    p_value = map_dbl(model, ~ summary(.x)$coefficients[1, 4]),
    equation = paste0("y = ", round(slope, 3), "x")
  ) %>%
  select(-model)

regression_table_3<- pairs_all %>%
  mutate(model = map2(station_x, station_y, ~ {
    x <- rain_filtered[[.x]]
    y <- rain_filtered[[.y]]
    df_pair <- tibble(x = x, y = y) %>% drop_na()
    if (nrow(df_pair) < 5) return(NULL)
    lm(y ~ x, data = df_pair)})) %>%
  filter(!map_lgl(model, is.null)) %>%
  mutate(slope = map_dbl(model, ~ coef(.x)[2]),
         intercept = map_dbl(model, ~ coef(.x)[1]),
         r = map2_dbl(station_x, station_y,
                      ~ cor(rain_filtered[[.x]], rain_filtered[[.y]],
                            use = "complete.obs")),
         r2 = map_dbl(model, ~ summary(.x)$r.squared),
         p_value = map_dbl(model, ~ summary(.x)$coefficients[2, 4]),
         equation = paste0( "y = ",
                            round(slope, 3), "x + ", round(intercept, 3))) %>%
  select(-model)


##Impute rain data
Rain_imp<-merge(rain_wide,TA,by="Date",all.x=TRUE,all.y=TRUE)

Rain_imp$T_filled<-ifelse(!is.na(Rain_imp$Tinta),
     Rain_imp$Tinta,
     coalesce((Rain_imp$Army.Camp* 0.832),(Rain_imp$JalamaBeach*0.57),
      (Rain_imp$Salsipuedes*0.782),(Rain_imp$RanchoSanJulian*1.185)))

Rain_imp$AC_filled<-ifelse(!is.na(Rain_imp$Army.Camp),
     Rain_imp$Army.Camp,
     coalesce((Rain_imp$Tinta* 1.129),(Rain_imp$JalamaBeach*0.711),
      (Rain_imp$Salsipuedes*0.961),(Rain_imp$RanchoSanJulian*1.414)))

##Now comparing full regression with each of the 3 sites
Rain_comp<-Rain_imp[,c(1,3,6,7,8,9)]


#2 iterations- 1 with 2020-2025 compared to true data another with just the 3 iterations (1990-1997 and 2010-2025)

#First Iteration for Tinta
Rain_comp$year<-format(Rain_comp$Date,format="%Y")
Real_Date_Comp<-Rain_comp %>% 
  filter(year>=2021)

RDC<-Real_Date_Comp
RDC$T_Sal<-RDC$Salsipuedes*0.782
RDC$T_JB<-RDC$JalamaBeach*0.57
RDC$T_RSJ<-RDC$RanchoSanJulian*1.185
RDC$T_AC<-RDC$Army.Camp*0.832

RDC$AC_Sal<-RDC$Salsipuedes*0.961
RDC$AC_JB<-RDC$JalamaBeach* 0.711
RDC$AC_RSJ<-RDC$RanchoSanJulian*1.414
RDC$AC_T<-RDC$Tinta*1.129
str(RDC)
library(dataRetrieval)

RDC<-addWaterYear(RDC)
RDC_year<-aggregate(cbind(T_Sal,T_JB,T_RSJ,T_AC,AC_Sal,AC_JB,AC_RSJ,AC_T)~waterYear,RDC,FUN=sum)
RDC_Tinta<-RDC[,c(1,7,9:12)]
RDC24<-RDC_Tinta[RDC_Tinta$Date>="2023-10-30"&RDC_Tinta$Date<="2024-04-15",]
df_long <- RDC24 %>%
  pivot_longer(cols = starts_with("T_"),
               names_to = "model",
               values_to = "value")

ggplot() + geom_line(data = df_long,
                     aes(Date, value, color = model),alpha = 0.6, size=1.1) +
  geom_line(data = RDC24,
            aes(Date, Tinta),color = "darkgray",alpha=0.9,size=1.1) +theme_minimal()

RDC_Tinta$month<-format(RDC_Tinta$Date,format="%m")
RDC_Tinta$monthyear<-format(RDC_Tinta$Date,format="%Y-%m")
RDC_T_monthly<-aggregate(cbind(T_Sal,T_JB,T_RSJ,T_AC,Tinta)~monthyear,RDC_Tinta,FUN=sum)
RDC_T_monthly$monthyear<-as.POSIXct(paste0(RDC_T_monthly$monthyear,"-01"),format="%Y-%m-%d")

df_long <- RDC_T_monthly %>%
  pivot_longer(cols = starts_with("T_"),
               names_to = "model",
               values_to = "value")

ggplot() + geom_line(data = df_long,
            aes(monthyear, value, color = model),alpha = 0.5) +
  geom_line(data = RDC_T_monthly,
            aes(monthyear, Tinta),color = "black",size = 1.2) +theme_minimal()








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

Rain_imp
Rain_imp<-addWaterYear(Rain_imp)
Rain_imp_yearly<-Rain_imp %>% 
  group_by(waterYear) %>% 
  summarise(across(-Date,~sum(.x,na.rm=TRUE)))



ggplot(Rain_imp_yearly)+geom_col(aes(x=waterYear,y=T_filled))








ggplot() + geom_line(data = df_long,
                     aes(monthyear, value, color = model),alpha = 0.5) +
  geom_line(data = RDC_T_monthly,
            aes(monthyear, Tinta),color = "black",size = 1.2) +theme_minimal()



















##############
##Regression not set to 0 y intercept

RDC<-Real_Date_Comp
RDC$T_Sal<-(RDC$Salsipuedes*0.788)+0.009
RDC$T_JB<-(RDC$JalamaBeach*0.571)+0.001
RDC$T_RSJ<-(RDC$RanchoSanJulian*1.15)+0.121
RDC$T_AC<-(RDC$Army.Camp*0.75)+0.196

RDC<-addWaterYear(RDC)
RDC_year<-aggregate(cbind(T_Sal,T_JB,T_RSJ,T_AC,AC_Sal,AC_JB,AC_RSJ,AC_T)~waterYear,RDC,FUN=sum)
RDC_Tinta<-RDC[,c(1,7,9:12)]
RDC24<-RDC_Tinta[RDC_Tinta$Date>="2023-10-30"&RDC_Tinta$Date<="2024-04-15",]
df_long <- RDC24 %>%
  pivot_longer(cols = starts_with("T_"),
               names_to = "model",
               values_to = "value")

ggplot() + geom_line(data = df_long,
                     aes(Date, value, color = model),alpha = 0.6, size=1.1) +
  geom_line(data = RDC24,
            aes(Date, Tinta),color = "darkgray",alpha=0.9,size=1.1) +theme_minimal()



RDC_Tinta$month<-format(RDC_Tinta$Date,format="%m")
RDC_Tinta$monthyear<-format(RDC_Tinta$Date,format="%Y-%m")
RDC_T_monthly<-aggregate(cbind(T_Sal,T_JB,T_RSJ,T_AC,Tinta)~monthyear,RDC_Tinta,FUN=sum)
RDC_T_monthly$monthyear<-as.POSIXct(paste0(RDC_T_monthly$monthyear,"-01"),format="%Y-%m-%d")

df_long <- RDC_T_monthly %>%
  pivot_longer(cols = starts_with("T_"),
               names_to = "model",
               values_to = "value")

ggplot() + geom_line(data = df_long,
                     aes(monthyear, value, color = model),alpha = 0.5) +
  geom_line(data = RDC_T_monthly,
            aes(monthyear, Tinta),color = "black",size = 1.2) +theme_minimal()




Rain_imp<-addWaterYear(Rain_imp)
Rain_imp_yearly<-Rain_imp %>% 
  group_by(waterYear) %>% 
  summarise(across(-Date,~sum(.x,na.rm=TRUE)))



ggplot(Rain_imp_yearly)+geom_col(aes(x=waterYear,y=T_filled))








ggplot() + geom_line(data = df_long,
                     aes(monthyear, value, color = model),alpha = 0.5) +
  geom_line(data = RDC_T_monthly,
            aes(monthyear, Tinta),color = "black",size = 1.2) +theme_minimal()
























































