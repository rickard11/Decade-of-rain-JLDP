#Library
library(tidyverse)
library(lubridate)
library(ggrepel)

library(tidyr)
library(ggplot2)
library(GGally)
library(ggpmisc)
library(ggpubr)

library(quantreg)
library(dataRetrieval)

#Function
panel_lm_stats <- function(data, mapping, ...) {
  x <- eval_data_col(data, mapping$x)
  y <- eval_data_col(data, mapping$y)
  fit <- lm(y ~ x)
  r  <- cor(x, y, use = "complete.obs")
  r2 <- summary(fit)$r.squared
  p  <- summary(fit)$coefficients[2, 4]
  sd_x <- sd(x, na.rm = TRUE)
  sd_y <- sd(y, na.rm = TRUE)
  ggplot(data = data, mapping = mapping) +geom_point(alpha = 0.6) +
    geom_smooth(method = "lm", se = FALSE, color = "blue") +
    annotate("text",x = min(x, na.rm = TRUE),y = max(y, na.rm = TRUE),
             hjust = 0,vjust = 1,size = 3,label = paste0(
               "r = ", round(r, 2),"\nR² = ", round(r2, 2),
               "\np = ", signif(p, 3), "\nSD(x) = ", round(sd_x, 2),
               "\nSD(y) = ", round(sd_y, 2))) +theme_minimal()}
#
H<-read.csv("Data/County Rain/Hollister.csv",skip=9)
JB<-read.csv("Data/County Rain/JalamaBeach.csv",skip=9)
PC<-read.csv("Data/County Rain/PointConception.csv",skip=9)
RSJ<-read.csv("Data/County Rain/RanchoSanJulian.csv",skip=9)
S<-read.csv("Data/County Rain/Salsipuedes.csv",skip=9)
LCH<-read.csv("Data/County Rain/Lompoc_City_hall.csv",skip=9)

#analysis by water year first
H_year<-aggregate(daily.rain~water.year,H,FUN=sum)
colnames(H_year)[2]<-"Hollister"
JB_year<-aggregate(daily.rain~water.year,JB,FUN=sum)
colnames(JB_year)[2]<-"Jalama"
PC_year<-aggregate(daily.rain~water.year,PC,FUN=sum)
colnames(PC_year)[2]<-"Point_Conc"
RSJ_year<-aggregate(daily.rain~water.year,RSJ,FUN=sum)
colnames(RSJ_year)[2]<-"San_Julio"
S_year<-aggregate(daily.rain~water.year,S,FUN=sum)
colnames(S_year)[2]<-"Salsipuedes"
LCH_year<-aggregate(daily.rain~water.year,LCH,FUN=sum)
colnames(LCH_year)[2]<-"Lompoc"

county<-merge(H_year,JB_year,by="water.year",all=TRUE)
county<-merge(county,PC_year,by="water.year",all=TRUE)
county<-merge(county,RSJ_year,by="water.year",all=TRUE)
county<-merge(county,S_year,by="water.year",all=TRUE)
county<-merge(county,LCH_year,by="water.year",all=TRUE)

#statistics on san julio (long term dataset)
ggplot(county,aes(x=water.year,y=San_Julio))+geom_col()
summary(county$San_Julio)
median(county$San_Julio, na.rm=TRUE)

# San Julio Departure from the mean
SJ_data <- county %>%
  drop_na(San_Julio) %>% 
  mutate(mean_val = mean(San_Julio),departure = San_Julio - mean_val)

a<-ggplot(SJ_data, aes(x = water.year, y = departure, fill = departure > 0)) +
  geom_col() +
  geom_hline(yintercept = 0, linetype = "dashed") +
  labs(title = "Departure from Mean Rancho San Julio Yearly Rainfall 
       100 Year Mean = 24.2 inches",
       y = "Deviation from Mean", x = "Category") +
  scale_fill_manual(values = c("#DEC9B6", "#D0F0C0"), name = "Above Mean") +
  theme_minimal()
ggsave("figures/San_Julio_Departure_from_mean.png")

#San Julio Cumulative rainfall with wettest and dryest year highlighted
RSJ$Date<-as.Date(paste0(RSJ$year,"-",RSJ$month,"-",RSJ$day))

df2 <- RSJ %>%
  group_by(water.year) %>%
  arrange(Date) %>%
  mutate(cum_rain = cumsum(daily.rain),day_of_year = yday(Date)) %>%
  ungroup()

df2 <- RSJ %>%
  mutate(wy_start = as.Date(paste0(water.year - 1, "-09-01")),
    wy_day = as.integer(Date - wy_start) + 1) %>%
  group_by(water.year) %>%
  arrange(Date) %>%
  mutate(cum_rain = cumsum(daily.rain)) %>% ungroup()

# Total rainfall per year
year_totals <- df2 %>%
  group_by(water.year) %>%
  summarise(total = sum(daily.rain, na.rm = TRUE))

wet_year <- year_totals %>% slice_max(total, n = 1)
dry_year <- year_totals %>% slice_min(total, n = 1)

df2 <- df2 %>%
  mutate(type = case_when(water.year == wet_year$water.year ~ "Wettest",
    water.year == dry_year$water.year ~ "Driest", TRUE ~ "Other"))

labels <- df2 %>%
  filter(type != "Other") %>%
  group_by(water.year, type) %>%
  slice_max(wy_day) %>%
  left_join(year_totals, by = "water.year") %>%
  mutate(label = paste0("WY ", water.year, "\n",round(total, 1)))

# Plot
b<-ggplot(df2, aes(wy_day, cum_rain, group = water.year)) +
  geom_line(color = "grey80", linewidth = 0.4) +
  geom_line(data = subset(df2, type == "Wettest"),color = "darkgreen", linewidth = 1.2) +
  geom_line(data = subset(df2, type == "Driest"),color = "darkred", linewidth = 1.2) +
  geom_text_repel(data = labels,aes(label = label),size = 4,show.legend = FALSE) +
  labs(x = "Day of Water Year", y = "Cumulative Rainfall",
    title = "Cumulative Rainfall by Water Year") +theme_bw()

ggsave("figures/RSJ_Cumulative_rainfall.png")

#################################################################################
#RSJ daily vs Jalama
JB$Date<-as.Date(paste0(JB$year,"-",JB$month,"-",JB$day))
Jb<-JB[,c(6,7,14)]
colnames(Jb)[1]<-"Jalama"
RSJ$Date<-as.Date(paste0(RSJ$year,"-",RSJ$month,"-",RSJ$day))
Rsj<-RSJ[,6:8]
colnames(Rsj)[1]<-"San_Julio"
comp<-merge(Rsj,Jb,by="Date")

ggplot(comp,aes(x=San_Julio,y=Jalama))+geom_point()+theme_bw()+
  geom_smooth(method = "lm", se = FALSE) +
  stat_regline_equation(label.x = 0.5, label.y = 7) + # Add the equation
  stat_cor(aes(label = after_stat(rr.label)), label.x = 0.5, label.y = 6.5)+
  ggtitle("Jalama and San Julio Daily Rainfall Comparison")
ggsave("figures/daily_regression_San_Julio.png")

###############################################################################
##wATER YEAR COMPARISONS
reg<-county[,2:7]
ggplot(reg,aes(x=San_Julio,y=Jalama))+geom_point()+theme_bw()+
  geom_smooth(method = "lm", se = FALSE) +
  stat_regline_equation(label.x = 0.5, label.y = 7) + # Add the equation
  stat_cor(aes(label = after_stat(rr.label)), label.x = 0.5, label.y = 6.5)+
  ggtitle("Jalama Beach and Rancho Sana Julio Water Year Regression")
model <- lm(Jalama~San_Julio, data = reg)
summary(model)

ggplot(reg,aes(x=San_Julio,y=Point_Conc))+geom_point()+theme_bw()+
  geom_smooth(method = "lm", se = FALSE) +
  stat_regline_equation(label.x = 0.5, label.y = 7) + # Add the equation
  stat_cor(aes(label = after_stat(rr.label)), label.x = 0.5, label.y = 6.5)
ggplot(reg,aes(x=San_Julio,y=Hollister))+geom_point()+theme_bw()+
  geom_smooth(method = "lm", se = FALSE) +
  stat_regline_equation(label.x = 0.5, label.y = 7) + # Add the equation
  stat_cor(aes(label = after_stat(rr.label)), label.x = 0.5, label.y = 6.5)
ggplot(reg,aes(x=San_Julio,y=Salsipuedes))+geom_point()+theme_bw()+
  geom_smooth(method = "lm", se = FALSE) +
  stat_regline_equation(label.x = 0.5, label.y = 7) + # Add the equation
  stat_cor(aes(label = after_stat(rr.label)), label.x = 0.5, label.y = 6.5)
ggplot(reg,aes(x=San_Julio,y=Lompoc))+geom_point()+theme_bw()+
  geom_smooth(method = "lm", se = FALSE) +
  stat_regline_equation(label.x = 0.5, label.y = 7) + # Add the equation
  stat_cor(aes(label = after_stat(rr.label)), label.x = 0.5, label.y = 6.5)

ggplot(reg,aes(x=Jalama,y=Hollister))+geom_point()+theme_bw()+
  geom_smooth(method = "lm", se = FALSE) +
  stat_regline_equation(label.x = 0.5, label.y = 7) + # Add the equation
  stat_cor(aes(label = after_stat(rr.label)), label.x = 0.5, label.y = 6.5)
ggplot(reg,aes(x=Jalama,y=Salsipuedes))+geom_point()+theme_bw()+
  geom_smooth(method = "lm", se = FALSE) +
  stat_regline_equation(label.x = 0.5, label.y = 7) + # Add the equation
  stat_cor(aes(label = after_stat(rr.label)), label.x = 0.5, label.y = 6.5)
ggplot(reg,aes(x=Jalama,y=Lompoc))+geom_point()+theme_bw()+
  geom_smooth(method = "lm", se = FALSE) +
  stat_regline_equation(label.x = 0.5, label.y = 7) + # Add the equation
  stat_cor(aes(label = after_stat(rr.label)), label.x = 0.5, label.y = 6.5)
ggplot(reg,aes(x=Jalama,y=Point_Conc))+geom_point()+theme_bw()+
  geom_smooth(method = "lm", se = FALSE) +
  stat_regline_equation(label.x = 0.5, label.y = 7) + # Add the equation
  stat_cor(aes(label = after_stat(rr.label)), label.x = 0.5, label.y = 6.5)



##############################################################################
##############################################################################
#Add in dendra data and ranchbot data, then compute daily and yearly regressions
Dendra<-read.csv("Data/Dendra/All_Dendra_Rain.csv")
Dendra$Date<-as.POSIXct(Dendra$Time,format="%Y-%m-%d")
Dendra$Time<-as.POSIXct(Dendra$Time,format="%Y-%m-%d %H:%M:%S")
Dendra_clean <- Dendra %>%
  mutate( across(where(is.numeric),
      ~ ifelse(.x < 0 | .x > 100, NA, .x / 25.4)))

colnames(Dendra)<-c("Date_Time","Army","Bunker","Cistern","Cojo","Cojo_HQ",
     "Jalachichi","Jalama_HQ","Lil_cojo","N_Beach","Oaks","Quarry","Ramajal",
      "Repeater","Sutter","Tinta","Date")

####################################################################################
####################################################################################
## Aggregate Dendra data to 8am nonsense and compare to COunty
na_sum <- function(x) {
  if (all(is.na(x))) NA_real_ else sum(x, na.rm = TRUE)}
Dendra<-Dendra[,1:16]
hourly_all <- Dendra %>%
  mutate(hour_start = floor_date(Date_Time, unit = "hour")) %>%
  group_by(hour_start) %>%
  summarise( across( -Date_Time,~ na_sum(.x) ),.groups = "drop")
hourly_all <- hourly_all %>%
  arrange(hour_start) %>%
  mutate( across(-hour_start,~ zoo::rollapply(.x, 24, na_sum, fill = NA, align = "right"),
      .names = "{.col}_24hr"))
daily_rain <- hourly_all %>%
  filter(hour(hour_start) == 8)
daily_rain <- daily_rain %>%
  mutate(across(where(is.numeric),
      ~ ifelse(.x < 0 | .x > 500, NA, .x / 25.4)))
Daily_Compare<-daily_rain[,17:31]
D<-ggpairs(Daily_Compare,upper = "blank",diag  = "blank",
           lower = list(continuous = panel_lm_stats))
daily_cut<-Daily_Compare[,c(1,10,15)]
D<-ggpairs(daily_cut,upper = "blank",diag  = "blank",
           lower = list(continuous = panel_lm_stats))
##Army and Tinta are the best sites
#Compare daily to San Julio
ti<-daily_rain[,c(1,31)]
ti$Date<-as.Date(ti$hour_start,format="%Y-%m-%d")
ti<-ti[,2:3]
ti<-ti %>% 
  drop_na(Tinta_24hr)
ar<-daily_rain[,c(1,17)]
ar$Date<-as.Date(ar$hour_start,format="%Y-%m-%d")
ar<-ar[,2:3]
ar<-ar %>% 
  drop_na(Army_24hr)
comp<-merge(ar,ti,by="Date",all=TRUE)
comp<-merge(comp,Rsj,by="Date")

ggplot(comp,aes(x=San_Julio,y=Tinta_24hr))+geom_point()+theme_bw()+
  geom_smooth(method = "lm", se = FALSE) +
  stat_regline_equation(label.x = 0.5, label.y = 5.5) + # Add the equation
  stat_cor(aes(label = after_stat(rr.label)), label.x = 0.5, label.y = 5)+
  xlim(0,6)+ylim(0,6)+xlab("Rancho San Julio") + ylab("Tinta")+
  ggtitle("Linear Regression of the Tinta Weather Station and Rancho San Julio County Rainfall (2021-2024)")
ggsave("figures/Tinta_San_Julio_Daily_Regression.png")

ggplot(comp,aes(x=San_Julio,y=Army_24hr))+geom_point()+theme_bw()+
  geom_smooth(method = "lm", se = FALSE) +
  stat_regline_equation(label.x = 0.5, label.y = 5.5) + # Add the equation
  stat_cor(aes(label = after_stat(rr.label)), label.x = 0.5, label.y = 5)+
  xlim(0,6)+ylim(0,6)


#Now aggregate for water year
comp$wtr_yr<-calcWaterYear(comp$Date)
wtr_yr_comp<-aggregate(cbind(Army_24hr,Tinta_24hr,San_Julio)~wtr_yr,comp,FUN=sum)

ggplot(wtr_yr_comp,aes(x=San_Julio,y=Army_24hr))+geom_point()+theme_bw()+
  geom_smooth(method = "lm", se = FALSE) +
  stat_regline_equation(label.x = 0.5, label.y = 5.5) + # Add the equation
  stat_cor(aes(label = after_stat(rr.label)), label.x = 0.5, label.y = 5)+
  xlab("Rancho San Julio")+ylab("Tinta")+ggtitle("Linear Regression of Tinta and Rancho San Julio for Water Years 2022-2024")
ggsave("figures/Yearly_Regression_Tinta_San_Julio.png")

ggplot(wtr_yr_comp,aes(x=San_Julio,y=Tinta_24hr))+geom_point()+theme_bw()+
  geom_smooth(method = "lm", se = FALSE) +
  stat_regline_equation(label.x = 0.5, label.y = 5.5) + # Add the equation
  stat_cor(aes(label = after_stat(rr.label)), label.x = 0.5, label.y = 5)+
  xlab("Rancho San Julio") + ylab("Tinta")

#################################################################################
#Imputing data
##Not using standard error because it is not homoscedastic.
#Instead use quantile regression
rq50 <- rq(Tinta_24hr ~ San_Julio, tau = 0.5, data = comp)
rq10 <- rq(Tinta_24hr ~ San_Julio, tau = 0.1, data = comp)
rq90 <- rq(Tinta_24hr ~ San_Julio, tau = 0.9, data = comp)

Rsj$Tinta_est  <- predict(rq50, Rsj)
Rsj$Tinta_low  <- predict(rq10, Rsj)
Rsj$Tinta_high <- predict(rq90, Rsj)

Rsj$wtr_yr<-calcWaterYear(Rsj$Date)
Tinta_Rsj_est_rain_days<-aggregate(cbind(Tinta_est,Tinta_low,Tinta_high)~wtr_yr,Rsj,FUN=sum)

###Try based on monthly rain
monthly<-comp
monthly$month<-format(monthly$Date,format="%b-%Y")
monthly_agg<-aggregate(cbind(Tinta_24hr,Army_24hr,San_Julio)~month,monthly,FUN=sum)

ggplot(monthly_agg,aes(x=San_Julio,y=Tinta_24hr))+geom_point()+theme_bw()+
  geom_smooth(method = "lm", se = FALSE) +
  stat_regline_equation(label.x = 0.5, label.y = 5.5) + # Add the equation
  stat_cor(aes(label = after_stat(rr.label)), label.x = 0.5, label.y = 5)+
  xlim(0,6)+ylim(0,6)+xlab("Rancho San Julio") + ylab("Tinta")+
  ggtitle("Linear Regression of the Tinta Weather Station and Rancho San Julio County Rainfall (2021-2024)")
ggsave("figures/monthly_Regression_Tinta_San_Julio.png")

# Fit quantile regressions for monthly data
rq50 <- rq(Tinta_24hr ~ San_Julio, tau = 0.5, data = monthly_agg)
rq10 <- rq(Tinta_24hr ~ San_Julio, tau = 0.1, data = monthly_agg)
rq90 <- rq(Tinta_24hr ~ San_Julio, tau = 0.9, data = monthly_agg)

Rsj_long_month<-Rsj
Rsj_long_month$month<-format(Rsj_long_month$Date,format="%b-%Y")
Rsj_long_month_agg<-aggregate(San_Julio~month,Rsj_long_month_agg_long_month,FUN=sum)

Rsj_long_month_agg$Tinta_est  <- predict(rq50, Rsj_long_month_agg)
Rsj_long_month_agg$Tinta_low  <- predict(rq10, Rsj_long_month_agg)
Rsj_long_month_agg$Tinta_high <- predict(rq90, Rsj_long_month_agg)

Rsj_long_month_agg$Date<-as.Date(paste0(Rsj_long_month_agg$month,"-01"),format="%b-%Y-%d")
Rsj_long_month_agg$wtr_yr<-calcWaterYear(Rsj_long_month_agg$Date)
Tinta_Rsj_est_rain_fr_mo<-aggregate(cbind(Tinta_est,Tinta_low,Tinta_high)~wtr_yr,Rsj_long_month_agg,FUN=sum)
Tinta_Rsj_est_rain_fr_mo$source<-"Rancho San Julio Monthly Quantile Regression"
###Try based on weekly
weekly<-comp
weekly$week<-format(monthly$Date,format="%W-%Y")
weekly_agg<-aggregate(cbind(Tinta_24hr,Army_24hr,San_Julio)~week,weekly,FUN=sum)

ggplot(weekly_agg,aes(x=San_Julio,y=Tinta_24hr))+geom_point()+theme_bw()+
  geom_smooth(method = "lm", se = FALSE) +
  stat_regline_equation(label.x = 0.5, label.y = 5.5) + # Add the equation
  stat_cor(aes(label = after_stat(rr.label)), label.x = 0.5, label.y = 5)+
  xlim(0,6)+ylim(0,6)+xlab("Rancho San Julio") + ylab("Tinta")+
  ggtitle("Linear Regression of the Tinta Weather Station and Rancho San Julio County Rainfall (2021-2024)")
ggsave("figures/weekly_Regression_Tinta_San_Julio.png")


# Fit quantile regressions
rq50 <- rq(Tinta_24hr ~ San_Julio, tau = 0.5, data = weekly_agg)
rq10 <- rq(Tinta_24hr ~ San_Julio, tau = 0.1, data = weekly_agg)
rq90 <- rq(Tinta_24hr ~ San_Julio, tau = 0.9, data = weekly_agg)

Rsj$Tinta_est_m  <- predict(rq50, Rsj)
Rsj$Tinta_low_m  <- predict(rq10, Rsj)
Rsj$Tinta_high_m <- predict(rq90, Rsj)

Tinta_Rsj_est_rain_months<-aggregate(cbind(Tinta_est_m,Tinta_low_m,Tinta_high_m)~wtr_yr,Rsj,FUN=sum)


#################################################################################
##Saving first bit of imputed data Woo!!
#################################################################################
Century_data<-Tinta_Rsj_est_rain_fr_mo[2:28,]
write.csv(Century_data,"Data/Century_data.csv")
###############################################################################
#Jalama Monthly, weekly and yearly comparison
###############################################################################
JB_simp<-JB[,c(2,6,14)]
RSJ_simp<-RSJ[,c(2,6,8)]
J_comp<-merge(RSJ_simp,JB_simp,by=c("Date","water.year"))
  
weekly<-J_comp
str(weekly)
weekly$week<-format(weekly$Date,format="%W-%Y")
weekly_agg<-aggregate(cbind(daily.rain,San_Julio)~week,weekly,FUN=sum)

ggplot(weekly_agg,aes(x=San_Julio,y=daily.rain))+geom_point()+theme_bw()+
  geom_smooth(method = "lm", se = FALSE) +
  stat_regline_equation(label.x = 0.5, label.y = 5.5) + # Add the equation
  stat_cor(aes(label = after_stat(rr.label)), label.x = 0.5, label.y = 5)+
  xlab("Rancho San Julio") + ylab("Jalama")+
  ggtitle("Weekly Regression of Jalama and Rancho San Julio County Rainfall")
ggsave("figures/weekly_Jalama_San_Julio.png")

#############
monthly<-J_comp
monthly$month<-format(monthly$Date,format="%b-%Y")
monthly_agg<-aggregate(cbind(daily.rain,San_Julio)~month,monthly,FUN=sum)

ggplot(monthly_agg,aes(x=San_Julio,y=daily.rain))+geom_point()+theme_bw()+
  geom_smooth(method = "lm", se = FALSE) +
  stat_regline_equation(label.x = 0.5, label.y = 5.5) + # Add the equation
  stat_cor(aes(label = after_stat(rr.label)), label.x = 0.5, label.y = 5)+
  xlab("Rancho San Julio") + ylab("Jalama")+
  ggtitle("Linear Regression of Jalama and Rancho San Julio County Rainfall")
ggsave("figures/monthly_Jalama_San_Julio.png")


######Yearly
yearly_agg<-aggregate(cbind(daily.rain,San_Julio)~water.year,J_comp,FUN=sum)

ggplot(yearly_agg,aes(x=San_Julio,y=daily.rain))+geom_point()+theme_bw()+
  geom_smooth(method = "lm", se = FALSE) +
  stat_regline_equation(label.x = 0.5, label.y = 17) + # Add the equation
  stat_cor(aes(label = after_stat(rr.label)), label.x = 0.5, label.y = 13)+
  xlab("Rancho San Julio") + ylab("Jalama")+
  ggtitle("Yearly Regression of Jalama and Rancho San Julio County Rainfall")
ggsave("figures/yearly_Jalama_San_Julio.png")



#################################################################################
#Now trying multiple linear regression
#################################################################################
#Making a dataframe with the desierd sites
S$Date<-as.Date(paste0(S$year,"-",S$month,"-",S$day))
colnames(S)[6]<-"Salsipuedes"
PC$Date<-as.Date(paste0(PC$year,"-",PC$month,"-",PC$day))
colnames(PC)[6]<-"Point_Conc"
RSJ$Date<-as.Date(paste0(RSJ$year,"-",RSJ$month,"-",RSJ$day))
colnames(RSJ)[6]<-"San_Julio"
#

MLR<-merge(S,PC,by="Date")
MLR<-merge(MLR,RSJ,by="Date")
MLR<-MLR[,c(1,7,19,26)]
MLR<-merge(MLR,ti,by="Date")

mlr <- lm(Tinta_24hr ~ San_Julio + Point_Conc + Salsipuedes, data = MLR)

summary(mlr)
rq50 <- rq(Tinta_24hr ~ San_Julio + Point_Conc + Salsipuedes, tau = 0.5, data = MLR)
rq10 <- rq(Tinta_24hr ~ San_Julio + Point_Conc + Salsipuedes, tau = 0.1, data = MLR)
rq90 <- rq(Tinta_24hr ~ San_Julio + Point_Conc + Salsipuedes, tau = 0.9, data = MLR)

MLR <- MLR %>%
  mutate(Tinta_est_mu  = predict(rq50, MLR),
    Tinta_low_mu  = predict(rq10, MLR),Tinta_high_mu = predict(rq90, MLR))


MLR<- MLR%>%
  mutate(across(c(Tinta_est_mu, Tinta_low_mu, Tinta_high_mu), ~ pmax(0, .x)))

#Merge by water year
MLR$wtr_yr<-calcWaterYear(MLR$Date)
MLR_daily_reg_yearly<-aggregate(cbind(Tinta_est,Tinta_low,Tinta_high)~wtr_yr,Rsj,FUN=sum)

##########################
#redo to try monthly
##########################
#

MLR<-merge(S,PC,by="Date")
MLR<-merge(MLR,RSJ,by="Date")
MLR<-MLR[,c(1,7,19,26)]

MLR_reg<-merge(MLR,ti,by="Date")

monthly<-MLR_reg
monthly$month<-format(monthly$Date,format="%b-%Y")
monthly_agg<-aggregate(cbind(Salsipuedes,Point_Conc,San_Julio,Tinta_24hr)~month,monthly,FUN=sum)

MLR_reg <- lm(Tinta_24hr ~ San_Julio + Point_Conc + Salsipuedes, data = monthly_agg)

summary(MLR_reg)
rq50 <- rq(Tinta_24hr ~ San_Julio + Point_Conc + Salsipuedes, tau = 0.5, data = monthly_agg)
rq10 <- rq(Tinta_24hr ~ San_Julio + Point_Conc + Salsipuedes, tau = 0.1, data = monthly_agg)
rq90 <- rq(Tinta_24hr ~ San_Julio + Point_Conc + Salsipuedes, tau = 0.9, data = monthly_agg)

MLR <- MLR %>%
  mutate(Tinta_est_mu_mo  = predict(rq50, MLR),
         Tinta_low_mu_mo  = predict(rq10, MLR),Tinta_high_mu_mo = predict(rq90, MLR))


MLR<- MLR%>%
  mutate(across(c(Tinta_est_mu_mo, Tinta_low_mu_mo, Tinta_high_mu_mo), ~ pmax(0, .x)))

#Merge by water year
monthly_agg$Date<-as.Date(paste0(monthly_agg$month,"-01"),format="%b-%Y-%d")
monthly_agg$wtr_yr<-calcWaterYear(monthly_agg$Date)
MLR_monthly_reg_yearly<-aggregate(cbind(Tinta_est_mu_mo,Tinta_low_mu_mo,Tinta_high_mu_mo)~wtr_yr,MLR,FUN=sum)
