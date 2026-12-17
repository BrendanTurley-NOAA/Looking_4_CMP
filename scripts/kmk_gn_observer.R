
library(dplyr)
library(fields)
library(lubridate)
library(readxl)
library(terra)
library(maps)
library(marmap)
library(cmocean)
library(sf)
library(NISTunits)

bathy <- getNOAA.bathy(-99,-75,23,40,resolution = 1)

setwd("C:/Users/brendan.turley/Documents/data/shapefiles/Florida_Shoreline__1_to_40_2C000_Scale_-shp")
fl_shp <- vect('Florida_Shoreline__1_to_40_2C000_Scale_.shp')
# Leaflet requires longitude/latitude coordinates
fl_shp <- project(fl_shp, "EPSG:4326")
fl_sf <- st_as_sf(fl_shp)

### load observer data
setwd("C:/Users/brendan.turley/Documents/data/Fishery_observer_data/GillnetExtraction for Coastal Pelagics20240924044848/Gillnet Request (09_24_24)/Gillnet Request (09_24_24)")

trip <- read_excel('TRIP_SUMMARY.xlsx') |>
  subset(REGION_DESC=='GULF OF MEXICO')

haul <- read_excel('HAUL_LOG.xlsx') |>
  subset(TRIP_ID %in% trip$TRIP_ID)
haul <- utils::type.convert(haul)

catch <- read_excel('CATCH_LOG.xlsx') |>
  subset(TRIP_ID %in% trip$TRIP_ID)
gear <- read_excel('GEAR_LOG.xlsx') |>
  subset(TRIP_ID %in% trip$TRIP_ID)
panel <- read_excel('PANEL_LOG.xlsx') |>
  subset(TRIP_ID %in% trip$TRIP_ID)
animal <- read_excel('ANIMAL_LOG.xlsx') |>
  subset(TRIP_ID %in% trip$TRIP_ID)


### subset for KMK hauls and pull unique trip IDs
# kmk_h <- subset(haul, TARGET_SPECIES=='King Mackerel' &
#                   GEAR_TYPE=='GILL NETS, DRIFT, RUNAROUND')
kmk_h <- subset(haul, TARGET_SPECIES=='King Mackerel')
kmk_id <- sort(unique(kmk_h$TRIP_ID))

boxplot(kmk_h$SET_BEGIN_TEMP, kmk_h$HAUL_BEGIN_TEMP)
boxplot(kmk_h$SET_BEGIN_TEMP~year(kmk_h$SET_BEGIN_DATE), 
  varwidth=T, at = sort(unique(year(kmk_h$SET_BEGIN_DATE))), outline = T, lty = 1)
boxplot(kmk_h$HAUL_BEGIN_TEMP~year(kmk_h$HAUL_BEGIN_DATE), 
  varwidth=T, at = sort(unique(year(kmk_h$HAUL_BEGIN_DATE))), outline = T, lty = 1)

kmk_peek <- subset(catch, is.element(TRIP_ID, kmk_id))
kmk_c <- subset(catch, is.element(TRIP_ID, kmk_id), 
  select = c(TRIP_ID, HAUL_NBR, SP_COMMON_NAME, TOTAL_NUM_KEPT)) |>
  subset(SP_COMMON_NAME=='King Mackerel') |>
  subset(TOTAL_NUM_KEPT > 0)

kmk_hc <- subset(kmk_h, CATCH == 'Y') |>
  merge(kmk_c, by = c("TRIP_ID", "HAUL_NBR"), all.x = TRUE)

kmk_t <- subset(trip, TRIP_ID %in% kmk_id, select = c(TRIP_ID, DATE_LANDED, LANDING_CITY, LANDING_STATE))
kmk_t$LANDING_CITY[grep("everglades", kmk_t$LANDING_CITY, ignore.case = TRUE)] <- "EVERGLADES CITY"
kmk_t$LANDING_CITY[grep("FORT MYERS", kmk_t$LANDING_CITY, ignore.case = TRUE)] <- "FORT MYERS"
table(kmk_t$DATE_LANDED |> year(), kmk_t$LANDING_CITY)

 kmk_merge <- merge(kmk_t, kmk_hc, by = 'TRIP_ID', all.x = TRUE) |>
  subset(!is.na(SET_BEGIN_LAT_CONV)) |>
  subset(!is.na(SET_BEGIN_LONG_CONV)) |>
  subset(!is.na(TOTAL_NUM_KEPT)) |>
  subset(!is.na(SET_BEGIN_TEMP)) |>
  subset(!is.na(HAUL_BEGIN_TEMP))

dealer_tot <- aggregate(TOTAL_NUM_KEPT ~ LANDING_CITY, data = kmk_merge, sum, na.rm = T) |>
  setNames(c('city','num_KGM')) |>
  arrange(desc(num_KGM))

#### ---- ####
library(tidygeocoder)
library(dplyr)

cities <- tibble::tibble(
  city = unique(dealer_tot$city),
  state = 'FL',
  country = "United States"
)
port_coords <- cities |>
  geocode(
    city = city,
    state = state,
    method = "osm",
    lat = latitude,
    long = longitude
  ) |>
  merge(dealer_tot, by.x = 'city', by.y = 'city', all.x = T)

library(leaflet)

kmk_locs <- data.frame(long = -kmk_hc$HAUL_BEGIN_LONG_CONV,
  lat = kmk_hc$HAUL_BEGIN_LAT_CONV,
  year = year(kmk_hc$SET_END_DATE),
  date = kmk_hc$SET_END_DATE,
  num_KGM = kmk_hc$TOTAL_NUM_KEPT,
  set_degC = NISTdegFtOdegC(kmk_hc$SET_BEGIN_TEMP)) |> na.omit()

# leaflet(kmk_locs) %>% addTiles() %>% addMarkers()

year_pal <- colorFactor(
  palette = "rocket",
  domain = kmk_locs$year
)

map <- leaflet(kmk_locs) |>
  # addTiles() |>
  addProviderTiles("Esri.OceanBasemap") |>
  # addProviderTiles("Stadia.AlidadeSatellite") |>
  addCircleMarkers(
    lng = ~long,
    lat = ~lat,
    color = 'black',
    fillColor = ~year_pal(year),
    fillOpacity = 0.8,
    radius = ~(num_KGM) / max(num_KGM, na.rm = T) * 20,
    stroke = T,
    weight = 2,
    popup = ~paste0(
    "Date: ", year,
    "<br>Latitude: ", lat,
    "<br>Longitude: ", long,
    "<br>Number Kept: ", num_KGM,
    "<br>Set Temperature (deg C): ", round(set_degC, 2))
  ) |>
  addLegend(
    position = "bottomright",
    pal = year_pal,
    values = ~year,
    title = "Year"
  ) |>
  addAwesomeMarkers(
    data = port_coords,
    lng = ~longitude,
    lat = ~latitude,
    icon = awesomeIcons(
      icon = "anchor",
      library = "fa",
      markerColor = "blue",
      iconColor = "white"
    ),
    group = "Ports",
    popup = ~paste0(
      city,
      "<br>Number of KGM Landed: ", num_KGM)
  ) #|>
  # addPolygons(
  #   data = fl_sf,
  #   color = "black",
  #   weight = 1,
  #   fillColor = "transparent",
  #   fillOpacity = 0.2
  # )

map

setwd("C:/Users/brendan.turley/Documents/R_projects/Looking_4_CMP/figs")
htmlwidgets::saveWidget(
  map,
  "kmk_map.html",
  selfcontained = TRUE
)
#### ---- ####

yr_cent <- aggregate(cbind(long, lat) ~ year, data = kmk_locs, FUN = mean)

plot(yr_cent$long, yr_cent$lat, type = 'b', pch = 19, asp = 1)
points(kmk_locs$long, kmk_locs$lat, col = 'red', pch = 19)

plot(kmk_locs$long, kmk_locs$lat, col = 'red', pch = 19, asp = 1)
points(yr_cent$long, yr_cent$lat, col = 'blue', pch = 19)

set_km <- kmeans(kmk_locs[, c("long", "lat")], centers = 6)
kmk_locs$cluster <- set_km$cluster
plot(kmk_locs$long, kmk_locs$lat, col = kmk_locs$cluster, pch = 19, asp = 1)
plot(year(kmk_locs$date), kmk_locs$cluster)

### number of unique trips = 78
length(kmk_id)

# plot(-kmk_h$SET_END_LONG_CONV, kmk_h$SET_END_LAT_CONV, asp = 1)
# plot(fl_shp, add=T)

### number of unique sets = 94
addmargins(table(month(kmk_h$SET_BEGIN_DATE), year(kmk_h$SET_BEGIN_DATE), useNA = 'always'))


hist(kmk_h$WAVE_HEIGHT_FT)
hist(kmk_h$WIND_SPEED_KTS)
hist(as.numeric(kmk_h$WIND_DIRECTION_DEG))
hist(kmk_h$SET_BEGIN_TIME)

hist(kmk_h$SET_BEGIN_TEMP, breaks = seq(58,81,1))
hist(kmk_h$HAUL_BEGIN_TEMP, breaks = seq(60, 82, 1))
boxplot(kmk_h$SET_BEGIN_TEMP, kmk_h$HAUL_BEGIN_TEMP)

set_degc <- NISTdegFtOdegC(kmk_hc$SET_BEGIN_TEMP)
haul_degc <- NISTdegFtOdegC(kmk_hc$HAUL_BEGIN_TEMP)

setwd('c:/Users/brendan.turley/Documents/R_projects/Looking_4_CMP/figs')
png('kmk_temp_boxplot.png', width = 10, height = 6, units = 'in', res = 300)
par(mar = c(5, 4, 1, 1))
layout(matrix(c(1,2), nrow = 1, byrow = T), widths = c(1.5, 3))
boxplot(set_degc, haul_degc, 
  ylim = c(min(c(set_degc, haul_degc), na.rm = T), max(c(set_degc, haul_degc), na.rm = T)),
  horizontal = F, outline = F, lty = 1, staplewex = 0, lwd = 2, las = 1,
  names = c('Set', 'Haul'), ylab = 'Temperature (deg C)')
points(jitter(rep(1, length(set_degc)), 16), set_degc, pch = 21, 
  bg = rgb(34, 139, 34, alpha = .7*255, maxColorValue = 255))
points(jitter(rep(2, length(haul_degc)), 8), haul_degc, pch = 24, 
  bg = rgb(153, 50, 204, alpha = .7*255, maxColorValue = 255))
abline(h = c(20, 26), lty = 5, lwd = 2, col = 2)

plot(as.Date(kmk_hc$SET_BEGIN_DATE), set_degc, 
  pch = 21, bg = rgb(34, 139, 34, alpha = .5*255, maxColorValue = 255),
  ylab = '', xlab = 'Year', xaxt = 'n', las = 1, cex = kmk_hc$TOTAL_NUM_KEPT/ max(kmk_hc$TOTAL_NUM_KEPT, na.rm = T) * 3,
  ylim = c(min(c(set_degc, haul_degc), na.rm = T), max(c(set_degc, haul_degc), na.rm = T)))
axis.Date(1, at = seq(as.Date('1998-01-01'), as.Date('2024-12-31'), by = 'year'), format = '%Y')
points(as.Date(kmk_h$HAUL_BEGIN_DATE)+60, haul_degc, 
  pch = 24, bg = rgb(153, 50, 204, alpha = .5*255, maxColorValue = 255),
  cex = kmk_hc$TOTAL_NUM_KEPT/ max(kmk_hc$TOTAL_NUM_KEPT, na.rm = T) * 3)
abline(h = c(20, 26), lty = 5, lwd = 2, col = 2)
dev.off()


plot(set_degc, kmk_hc$SET_BEGIN_LAT_CONV, 
  pch = 21, bg = rgb(34, 139, 34, alpha = .5*255, maxColorValue = 255),
  ylab = 'Latitude', xlab = 'Temperature (deg c)', las = 1, 
  cex = kmk_hc$TOTAL_NUM_KEPT/ max(kmk_hc$TOTAL_NUM_KEPT, na.rm = T) * 3)
abline(v = c(20, 26), lty = 5, lwd = 2, col = 2)

plot(-kmk_hc$SET_BEGIN_LONG_CONV, kmk_hc$SET_BEGIN_LAT_CONV, 
  pch = 21, bg = rgb(34, 139, 34, alpha = .5*255, maxColorValue = 255),
  ylab = 'Latitude', xlab = 'Longitude', las = 1, asp = 1,
  cex = set_degc / max(set_degc, na.rm = T))

barplot(table(kmk_h$BOTTOM_TYPE_DESC))

hist(kmk_h$BOTTOM_DEPTH_FT)

hist(kmk_h$GEAR_SOAK_HOURS)
summary(kmk_h$GEAR_SOAK_HOURS)

plot(kmk_h$WAVE_HEIGHT_FT, kmk_h$WIND_SPEED_KTS)
plot(kmk_h$GEAR_SOAK_HOURS, kmk_h$WIND_SPEED_KTS)
plot(as.numeric(kmk_h$WIND_DIRECTION_DEG), kmk_h$WIND_SPEED_KTS)

### was there a change in depth fished over time?
plot(year(kmk_h$SET_BEGIN_DATE), -kmk_h$BOTTOM_DEPTH_FT)
lines(lowess(year(kmk_h$SET_BEGIN_DATE), -kmk_h$BOTTOM_DEPTH_FT), col = 2, lwd = 2)
# lines(loess(-kmk_h$BOTTOM_DEPTH_FT ~ year(kmk_h$SET_BEGIN_DATE), na.action = 'na.exclude'), col = 4, lwd = 2)

### is fishing earlier or later over time?
plot(year(kmk_h$SET_BEGIN_DATE), yday(kmk_h$SET_BEGIN_DATE))
lines(lowess(year(kmk_h$SET_BEGIN_DATE), yday(kmk_h$SET_BEGIN_DATE)), col = 2, lwd = 2)
# lines(loess(yday(kmk_h$SET_BEGIN_DATE) ~ year(kmk_h$SET_BEGIN_DATE), na.action = 'na.exclude'), col = 4, lwd = 2)

### is water temperature changing over time?
plot(year(kmk_h$SET_BEGIN_DATE), kmk_h$SET_BEGIN_TEMP)
lines(lowess(year(kmk_h$SET_BEGIN_DATE), kmk_h$SET_BEGIN_TEMP), col = 2, lwd = 2)
# lines(loess(kmk_h$SET_BEGIN_TEMP ~ year(kmk_h$SET_BEGIN_DATE), na.action = 'na.exclude'), col = 4, lwd = 2)


### kmk trip summary
kmk_t <- subset(trip, is.element(TRIP_ID, kmk_id))

### number of vessels = 14
length(unique(kmk_t$VESSEL_NAME))
addmargins(table(kmk_t$VESSEL_NAME))
addmargins(table(kmk_t$LANDING_CITY))

aggregate(VESSEL_NAME ~ year(DATE_LANDED), data = kmk_t, 
  function(x) cbind(length(unique(x)) ,length(unique(x))/14)) |>
  setNames(c('year','vessels'))

barplot(table(kmk_t$SEA_DAYS))

addmargins(table(kmk_t$VESSEL_NAME, kmk_t$SEA_DAYS))
addmargins(table(year(kmk_t$DATE_LANDED), kmk_t$VESSEL_NAME))
addmargins(table(year(kmk_t$DATE_LANDED), kmk_t$SEA_DAYS))
addmargins(table(year(kmk_t$DATE_LANDED), kmk_t$SETS_QUANTITY))
addmargins(table(year(kmk_t$DATE_LANDED), month(kmk_t$DATE_LANDED)))
addmargins(table(year(kmk_t$DATE_LANDED), yday(kmk_t$DATE_LANDED)))

### number of vessels per year
aggregate(kmk_t$VESSEL_NAME, by = list(year(kmk_t$DATE_LANDED)),
          function(X) c(num = length(unique(X)), pro = length(unique(X))/14)) |>
  setNames(c('year','vessel'))
### number of seadays per year
aggregate(cbind(kmk_t$SEA_DAYS, kmk_t$SETS_QUANTITY), by = list(year(kmk_t$DATE_LANDED)), sum, na.rm = T)  |>
  setNames(c('year','seadays','sets'))
### number of seadays per vessel per year
aggregate(kmk_t$SEA_DAYS, by = list(kmk_t$VESSEL_NAME, year(kmk_t$DATE_LANDED)), sum)

addmargins(table(kmk_t$SETS_QUANTITY, kmk_t$SEA_DAYS))

plot(ymd(kmk_t$DATE_LANDED), kmk_t$SEA_DAYS)
plot(ymd(kmk_t$DATE_LANDED), kmk_t$SETS_QUANTITY)
plot(kmk_t$SETS_QUANTITY, kmk_t$SEA_DAYS)


kmk_c <- subset(catch, is.element(TRIP_ID, kmk_id))

kmk_catch <- subset(kmk_c, SP_COMMON_NAME=='King Mackerel') %>%
  group_by(TRIP_ID) %>%
  summarise_at(c('COUNT_00_30','COUNT_30_60','COUNT_60_90',
                 'COUNT_90_120','COUNT_120_150','COUNT_150_180',
                 'COUNT_180_210','COUNT_210_240'), sum, na.rm = T)

sapply(kmk_catch[,-1],sum)
rowSums(kmk_catch[,-1])
kmk_c$NUMBER_CAUGHT[which(kmk_c$SP_COMMON_NAME=='King Mackerel')]

kmk_c %>%
group_by(SP_COMMON_NAME) %>%
  summarise_at(c('COUNT_00_30','COUNT_30_60','COUNT_60_90',
                 'COUNT_90_120','COUNT_120_150','COUNT_150_180',
                 'COUNT_180_210','COUNT_210_240'), sum, na.rm = T) |>
  print(n=100)

kmk_c %>%
  group_by(SP_COMMON_NAME) %>%
  summarise_at(c('NUMBER_CAUGHT'), sum, na.rm = T) |>
  print(n=100)


aggregate(cbind(kmk_c$NUMBER_CAUGHT, kmk_c$TOTAL_NUM_KEPT, kmk_c$WEIGHT_LANDED),
          by = list(kmk_c$SP_COMMON_NAME), sum, na.rm = T)

aggregate(kmk_c$NUMBER_CAUGHT, by = list(kmk_c$TRIP_ID,kmk_c$SP_COMMON_NAME), sum, na.rm = T)
aggregate(kmk_c$WEIGHT_LANDED, by = list(kmk_c$TRIP_ID,kmk_c$SP_COMMON_NAME), sum, na.rm = T)



kmk_c_merge <- merge(subset(kmk_c, SP_COMMON_NAME=='King Mackerel'), haul, by = 'TRIP_ID', ALL.x = T)

hist(kmk_c_merge$NUMBER_CAUGHT/ kmk_c_merge$GEAR_SOAK_HOURS)

data.frame(TRIP_ID = kmk_c_merge$TRIP_ID,
           cpue = kmk_c_merge$NUMBER_CAUGHT/ kmk_c_merge$GEAR_SOAK_HOURS )

plot(year(kmk_c_merge$HAUL_END_DATE), kmk_c_merge$NUMBER_CAUGHT/ kmk_c_merge$GEAR_SOAK_HOURS, typ = 'n')
boxplot(kmk_c_merge$NUMBER_CAUGHT/kmk_c_merge$GEAR_SOAK_HOURS ~ year(kmk_c_merge$HAUL_END_DATE), varwidth=T ,
        at = sort(unique(year(kmk_c_merge$HAUL_END_DATE))), outline = F, lty = 1, add = T, staplewex = 0)
points(jitter(year(kmk_c_merge$HAUL_END_DATE)), kmk_c_merge$NUMBER_CAUGHT/ kmk_c_merge$GEAR_SOAK_HOURS,
       pch = 16)

plot(year(kmk_c_merge$HAUL_END_DATE), kmk_c_merge$NUMBER_CAUGHT, typ = 'n')
boxplot(kmk_c_merge$NUMBER_CAUGHT ~ year(kmk_c_merge$HAUL_END_DATE), varwidth=T ,
        at = sort(unique(year(kmk_c_merge$HAUL_END_DATE))), outline = F, lty = 1, add = T, staplewex = 0)
points(jitter(year(kmk_c_merge$HAUL_END_DATE)), kmk_c_merge$NUMBER_CAUGHT,
       pch = 16)

plot(year(kmk_c_merge$HAUL_END_DATE), kmk_c_merge$GEAR_SOAK_HOURS, typ = 'n')
boxplot(kmk_c_merge$GEAR_SOAK_HOURS ~ year(kmk_c_merge$HAUL_END_DATE), varwidth=T ,
        at = sort(unique(year(kmk_c_merge$HAUL_END_DATE))), outline = F, lty = 1, add = T, staplewex = 0)
points(jitter(year(kmk_c_merge$HAUL_END_DATE)), kmk_c_merge$GEAR_SOAK_HOURS,
       pch = 16)



### Lets standardize
#haul -
names(kmk_h)[-c(2:3)]
kmk_merge <- merge(kmk_h[,-2], kmk_c, by = c('TRIP_ID', 'HAUL_NBR', 'GEAR_NBR'), all = T) |>
  merge(gear[,-2], by = c('TRIP_ID', 'GEAR_NBR')) |>
  merge(panel[,-2], by = c('TRIP_ID', 'GEAR_NBR', 'PANEL_NBR'))

 kmk_merge$cpue <- kmk_merge$NUMBER_CAUGHT / kmk_merge$LENGTH * kmk_merge$DEPTH / kmk_merge$GEAR_SOAK_HOURS

kmk_merge_kmk <- subset(kmk_merge, SP_COMMON_NAME=='King Mackerel')
 
plot(year(kmk_merge_kmk$HAUL_END_DATE), kmk_merge_kmk$cpue, typ = 'n')
boxplot(kmk_merge_kmk$cpue ~ year(kmk_merge_kmk$HAUL_END_DATE), varwidth=T ,
        at = sort(unique(year(kmk_merge_kmk$HAUL_END_DATE))), outline = F, lty = 1, add = T, staplewex = 0)
points(jitter(year(kmk_merge_kmk$HAUL_END_DATE)), kmk_merge_kmk$cpue,
       pch = 16)

boxplot(kmk_merge_kmk$LENGTH ~ year(kmk_merge_kmk$HAUL_END_DATE), varwidth=T ,
        at = sort(unique(year(kmk_merge_kmk$HAUL_END_DATE))), outline = F, lty = 1, add = F, staplewex = 0)

boxplot(kmk_merge_kmk$MESHSIZE ~ year(kmk_merge_kmk$HAUL_END_DATE), varwidth=T ,
        at = sort(unique(year(kmk_merge_kmk$HAUL_END_DATE))), outline = F, lty = 1, add = F, staplewex = 0)

### scratch ---------------- 


table(trip_sum$TRIP_TYPE)

table(trip_sum$TRIP_TARGET) # unreliable; most fall into teleost
table(trip_sum$FALSE_STRIKE)

table(trip_sum$SETS_QUANTITY)
summary(trip_sum$SETS_QUANTITY)
hist(trip_sum$SETS_QUANTITY)

sum(trip_sum$SEA_DAYS, na.rm=T)
table(trip_sum$SEA_DAYS)
summary(trip_sum$SEA_DAYS)

table(trip_sum$SEA_DAYS, trip_sum$SETS_QUANTITY)

addmargins(table(year(trip_sum$DATE_LEFT), month(trip_sum$DATE_LEFT)))

image(1998:2024,1:12,table(year(trip_sum$DATE_LEFT), month(trip_sum$DATE_LEFT)))


barplot(table(trip_sum$TRIP_TARGET))
barplot(table(trip_sum$DEPARTURE_STATE))
barplot(table(year(trip_sum$DATE_LEFT)), las = 2)
barplot(table(month(trip_sum$DATE_LEFT)), las = 2)


setwd("C:/Users/brendan.turley/Documents/data/Fishery_observer_data/GillnetExtraction for Coastal Pelagics20240924044848/Gillnet Request (09_24_24)/Gillnet Request (09_24_24)")
haul <- read_excel('HAUL_LOG.xlsx')
haul <- utils::type.convert(haul)

table(haul$TARGET_SPECIES)

hist(haul$WAVE_HEIGHT_FT)
hist(haul$WIND_SPEED_KTS)
hist(haul$SET_BEGIN_TIME)

barplot(table(haul$BOTTOM_TYPE_DESC))

hist(haul$BOTTOM_DEPTH_FT)

hist(haul$GEAR_SOAK_HOURS)
summary(haul$GEAR_SOAK_HOURS)

plot(-haul$SET_BEGIN_LONG_CONV, haul$SET_BEGIN_LAT_CONV, ylim = c(24,45), asp = 1)

with(subset(haul, TARGET_SPECIES=='King Mackerel'),
     plot(-SET_BEGIN_LONG_CONV, SET_BEGIN_LAT_CONV, asp = 1))

with(subset(haul, TARGET_SPECIES=='Mixed Species'),
     plot(-SET_BEGIN_LONG_CONV, SET_BEGIN_LAT_CONV, asp = 1))

plot(haul$HAUL_BEGIN_TIME, haul$GEAR_SOAK_HOURS)


setwd("C:/Users/brendan.turley/Documents/data/Fishery_observer_data/GillnetExtraction for Coastal Pelagics20240924044848/Gillnet Request (09_24_24)/Gillnet Request (09_24_24)")
catch <- read_excel('CATCH_LOG.xlsx')

sort(table(catch$SP_COMMON_NAME))

kmk_catch <- subset(catch, SP_COMMON_NAME=='King Mackerel')
kmk_trips <- sort(unique(kmk_catch$TRIP_ID))

kmk_haul_ex <- subset(haul, is.element(haul$TRIP_ID, kmk_trips))
plot(-kmk_haul_ex$SET_BEGIN_LONG_CONV, kmk_haul_ex$SET_BEGIN_LAT_CONV, asp = 1, col = 4)
map('state', add = T, resolution = 0)

table(year(ymd(kmk_haul_ex$SET_BEGIN_DATE)), month(ymd(kmk_haul_ex$SET_BEGIN_DATE)))




kmk_haul <- subset(haul, TARGET_SPECIES=='King Mackerel' & SET_BEGIN_LAT_CONV<29)
kmk_haul$SET_BEGIN_DATE <- ymd(kmk_haul$SET_BEGIN_DATE)
addmargins(table(month(kmk_haul$SET_BEGIN_DATE), year(kmk_haul$SET_BEGIN_DATE)))
table(yday(kmk_haul$SET_BEGIN_DATE), year(kmk_haul$SET_BEGIN_DATE))

length(unique(kmk_haul$TRIP_ID))

plot(-kmk_haul$SET_BEGIN_LONG_CONV, kmk_haul$SET_BEGIN_LAT_CONV, asp = 1)

plot(year(kmk_haul$SET_BEGIN_DATE), yday(kmk_haul$SET_BEGIN_DATE))
boxplot(yday(kmk_haul$SET_BEGIN_DATE) ~ year(kmk_haul$SET_BEGIN_DATE))
boxplot((kmk_haul$HAUL_BEGIN_TEMP) ~ year(kmk_haul$SET_BEGIN_DATE))
boxplot((kmk_haul$HAUL_BEGIN_TEMP) ~ yday(kmk_haul$SET_BEGIN_DATE))
boxplot((kmk_haul$BOTTOM_DEPTH_FT) ~ yday(kmk_haul$SET_BEGIN_DATE))
plot(kmk_haul$BOTTOM_DEPTH_FT, kmk_haul$HAUL_BEGIN_TEMP)
barplot(table(year(kmk_haul$SET_BEGIN_DATE)))
table(kmk_haul$GEAR_TYPE)
table(kmk_haul$TRIP_TYPE)
plot(-kmk_haul$SET_BEGIN_LONG_CONV, kmk_haul$SET_BEGIN_LAT_CONV, asp = 1)
plot(year(kmk_haul$SET_BEGIN_DATE), kmk_haul$SET_BEGIN_LAT_CONV)
plot(year(kmk_haul$SET_BEGIN_DATE), kmk_haul$SET_BEGIN_LONG_CONV)
plot(year(kmk_haul$SET_BEGIN_DATE), kmk_haul$BOTTOM_DEPTH_FT)
plot(yday(kmk_haul$SET_BEGIN_DATE), kmk_haul$SET_BEGIN_LAT_CONV)
hist(kmk_haul$SET_BEGIN_TEMP)
hist(kmk_haul$HAUL_BEGIN_TEMP)
summary(kmk_haul$HAUL_BEGIN_TEMP)

kmk_id <- unique(kmk_haul$TRIP_ID)

kmk_trip <- trip_sum[is.element(trip_sum$TRIP_ID, kmk_id),]

sort(table(kmk_trip$VESSEL_NAME))
table(kmk_trip$SEA_DAYS)
sort(table(kmk_trip$DEPARTURE_CITY))
sort(table(kmk_trip$LANDING_CITY))
table(kmk_trip$DEPARTURE_CITY, kmk_trip$LANDING_CITY)
table(kmk_trip$FALSE_STRIKE)
table(kmk_trip$SEA_DAYS, kmk_trip$SETS_QUANTITY)
table(kmk_trip$DEPARTURE_CITY, kmk_trip$SETS_QUANTITY)
table(kmk_trip$LANDING_CITY, kmk_trip$SETS_QUANTITY)
table(kmk_trip$DEPARTURE_CITY, kmk_trip$SEA_DAYS)
table(kmk_trip$LANDING_CITY, kmk_trip$SEA_DAYS)

table(year(kmk_trip$DATE_LANDED), kmk_trip$SEA_DAYS)

kmk_catch <- catch[is.element(catch$TRIP_ID, kmk_id),]
kmk_catch_kmk <- subset(kmk_catch, SP_COMMON_NAME=='King Mackerel')

with(subset(kmk_catch, SP_COMMON_NAME=='King Mackerel'),
     aggregate(cbind(NUMBER_CAUGHT, TOTAL_NUM_KEPT, DISCARDED_LIVE, DISCARDED_DEAD, WEIGHT_LANDED),
               by = list(TRIP_ID), sum, na.rm = T))

aggregate(kmk_catch$NUMBER_CAUGHT, by = list(kmk_catch$TRIP_ID, kmk_catch$SP_COMMON_NAME), sum, na.rm = T)


# haul keep: vessel, port, date set, temp, depth, location, caught, kept, discard

kmk_haul_catch <- merge(kmk_haul, kmk_catch_kmk, by = 'TRIP_ID')

plot(-kmk_haul_catch$SET_BEGIN_LONG_CONV, kmk_haul_catch$SET_BEGIN_LAT_CONV, 
     asp = 1, cex = kmk_haul_catch$NUMBER_CAUGHT/1000)

plot(year(kmk_haul_catch$SET_BEGIN_DATE), kmk_haul_catch$NUMBER_CAUGHT)
plot(year(kmk_haul_catch$SET_BEGIN_DATE), kmk_haul_catch$DISCARDED_DEAD)
plot(kmk_haul_catch$SET_BEGIN_TEMP, (kmk_haul_catch$NUMBER_CAUGHT))
plot(kmk_haul_catch$SET_BEGIN_TEMP, (kmk_haul_catch$DISCARDED_DEAD))

### this is wrong because there is double counting/pseudo-reps of temp obs
# plot(density(kmk_haul_catch$SET_BEGIN_TEMP, 
#         weights = kmk_haul_catch$NUMBER_CAUGHT/sum(kmk_haul_catch$NUMBER_CAUGHT, na.rm = T),
#         na.rm = T))
# lines(density(kmk_haul_catch$SET_BEGIN_TEMP, na.rm = T), col = 2)


plot(-kmk_haul$SET_BEGIN_LONG_CONV, kmk_haul$SET_BEGIN_LAT_CONV,
     # xlim = range(kmk_haul$SET_BEGIN_LONG_CONV)
     asp = 1)
plot(fl_shp, add = T)
