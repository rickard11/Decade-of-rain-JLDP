#library
library(dplyr)
library(sf)
library(ggplot2)
library(viridis)
library(leaflet)
library(tidyr)
#data download
data<-read.csv("Data/Ranchbot/JLDP_rain_imputed_2_25_2026.csv")
data
unique(data$Name)

#Lets map out storm from 1/30/2024- 2/8/2024
str(data)
data$Date<-as.Date(data$Date)
storm1<-data[data$Date>="2025-11-12" & data$Date<="2025-11-22",]
storm1

storm1sum<-storm1 %>% 
  group_by(Name,x,y) %>% 
  summarize(Rain=sum(rain_imputed)) %>% 
  filter(!is.na(Rain))
            
storm1sum<-storm1sum[storm1sum$Rain>=4.92,]
#write.csv(storm1sum,"Data/Nov_2025_storm_sum.csv")

# convert to sf object
df_sf <- st_as_sf(storm1sum, coords = c("x", "y"), crs = 4326)

my_shapefile <- st_read("Data/shapefiles/TNCLands_CalGRO.shp")
my_shapefile_11 <- st_transform(my_shapefile, 4326)
my_shapefile_11 <- sf::st_zm(my_shapefile_11, drop = TRUE, what = "ZM")
my_shapefile_11 <- my_shapefile_11 |>
  st_zm(drop = TRUE, what = "ZM") |>
  st_transform(4326)



Dangermond <- leaflet(my_shapefile_11) %>%
  addTiles() %>%
  addProviderTiles("Esri.NatGeoWorldMap") %>%
  setView(lng = -120.45, lat = 34.5, zoom = 10) %>%
  addPolygons(
    color = "black", 
    fillColor = "pink",     # Border color
    weight = 1,          # Border width
    fillOpacity = 0.6,   # Fill transparency
    popup = ~LRM_TR_NA        # Optional: Add popups based on a column, e.g., 'NAME'
  ) %>% 
  addCircleMarkers(data=storm1sum, color="rain",
                   ~x, ~y,
                   radius = 1.5,)
Dangermond


##Add weather station Data
WS<-read.csv("Data/JLDP_weatherstation_rain_11_12_22_2025.csv")
WS_summ<-WS %>%
  summarise(across(where(is.numeric) & !Time, sum, na.rm = TRUE))
WS_summ<-pivot_longer(WS_summ,  cols = starts_with("Dangermond"), values_to = "Rain_mm", names_to = "Name")

WS_summ$Rain_in<-WS_summ$Rain_mm/25.4

WS_summ<-WS_summ[WS_summ$Rain_in>1 & WS_summ$Rain_in<100,]

WS_summ
unique(WS_summ$Name)
WS_summ$Name<-gsub("Dangermond_", "", WS_summ$Name)
WS_summ$Name<-gsub(".Rainfall.mm", "", WS_summ$Name)
WS_summ$Name<-gsub(".", " ", WS_summ$Name, fixed = TRUE)
WS_summ$Name<-gsub("Ramajal", "Ramajal Field", WS_summ$Name, fixed = TRUE)
write.csv(WS_summ,"Data/Dendra/JLDP_Weatherstation_Nov12_22_2025_total_rainfall.csv")


#Now make daily rainfall data for weather station 2026 water year
Dendra<-read.csv("Data/Dendra/All_Dendra_Rain.csv")
Dendra$Time<-as.POSIXct(Dendra$Time)
str(Dendra)
Dendra_daily<-Dendra %>%
  group_by(Time) %>% 
  summarise(across(where(is.numeric), sum, na.rm = TRUE))
Dendra_daily_26wy<-Dendra_daily[Dendra_daily$Time>="2025-10-01",]
colnames(Dendra_daily_26wy)<-c("Time","Army Camp","Bunker Hill","Cistern","Cojo Gate",
                               "Cojo HQ","Jalachichi","Jalama HQ","Little Cojo","North Beach",
                               "Oaks","Quarry","Ramajal Field","Repeator","Sutter","Tinta")
write.csv(Dendra_daily_26wy,"Data/jldp_weatherstation_rainfall_2026WY_wide_xy.csv")




###############
Dendra_daily_26wy_long<-pivot_longer(Dendra_daily_26wy,  cols = starts_with("Dangermond"), values_to = "Rain_mm", names_to = "Name")

Dendra_daily_26wy_long$Rain_in<-Dendra_daily_26wy_long$Rain_mm/25.4

Dendra_daily_26wy_long<-Dendra_daily_26wy_long[Dendra_daily_26wy_long$Rain_in>0 & Dendra_daily_26wy_long$Rain_in<20,]

unique(Dendra_daily_26wy_long$Name)
Dendra_daily_26wy_long$Name<-gsub("Dangermond_", "", Dendra_daily_26wy_long$Name)
Dendra_daily_26wy_long$Name<-gsub(".Rainfall.mm", "", Dendra_daily_26wy_long$Name)
Dendra_daily_26wy_long$Name<-gsub(".", " ", Dendra_daily_26wy_long$Name, fixed = TRUE)
Dendra_daily_26wy_long$Name<-gsub("Ramajal", "Ramajal Field", Dendra_daily_26wy_long$Name, fixed = TRUE)

#Append location
weather_loc<-read.csv("Data/jldp_weatherstations_xy.csv")
weather_loc<-weather_loc[,c(3,10,11)]
colnames(weather_loc)[1]<-"Name"

weather<-merge(Dendra_daily_26wy_long,weather_loc,by="Name",all.x=TRUE)










write.csv(weather,"Data/jldp_weatherstation_rainfall_2026WY_xy.csv")
