####Fort William####


#####Open Packages#####
library(openair)
library(tidyverse)
library(leaflet)
library(openairmaps)
library(sf)
library(ggplot2)
library(rnaturalearth)
library(rnaturalearthdata)

#####Metadata Check#####
#Import metadata for all air quality monitoring sites
alldat <- importMeta(source = "saqn", all = TRUE)

#Subset metadata for Fort William only
fw_meta <- alldat %>% 
  filter(code == "FW")

#View site characteristics (suburban background, start date, etc.)
View(fw_meta)

#####Import FW Data#####
FWdata <- importSAQN(
  site = "FW",              # Fort William monitoring station
  year = 2009:2019,         # Study period (pre-COVID)
  pollutant = "all",        # Import all pollutants
  meta = FALSE,
  ratified = FALSE,
  to_narrow = FALSE
)

# Inspect structure and completeness
View(FWdata)

#####Data Exploration#####
# Distribution of NOx concentrations
hist(
  FWdata$nox,
  main = "Distribution of NOx at Fort William",
  xlab = "NOx (µg/m³)"
)

# Summary of all available variables
summaryPlot(FWdata)

#####Seasonal Time Variation#####
#Examine diurnal, weekly, and seasonal patterns in NOx
timeVariation(
  FWdata,
  pollutant = "nox",
  main = "Seasonal and Diurnal Variation of NOx at Fort William"
)

#####Seasonal Calendar Plot#####
#Daily mean NOx concentrations across the study period
calendarPlot(
  FWdata,
  pollutant = "nox",
  year = 2014:2014,   # FIXED: now matches study period
  main = "Daily Mean NOx Concentrations at Fort William (2009–2019)"
)

#####Seasonal Polar Plot#####
#Relationship between NOx, wind speed, and wind direction by season
polarPlot(
  FWdata,
  pollutant = "nox",
  type = "season",
  statistic = "mean",
  main = "Seasonal Polar Plot of NOx at Fort William"
)

#####Monthly Mean Concentrations#####
#Longer-term temporal patterns using monthly means
timePlot(
  FWdata,
  pollutant = "nox",
  avg.time = "month",
  statistic = "mean",
  main = "Monthly Mean NOx Concentrations at Fort William"
)

####Site Map####

##### Convert to sf #####
sites_sf <- st_as_sf(alldat,
                     coords = c("longitude", "latitude"),
                     crs = 4326)

#####Separate Fort William#####
fw_sf <- sites_sf %>% filter(code == "FW")
other_sites <- sites_sf %>% filter(code != "FW")

#####Get Scotland Map#####
uk <- ne_countries(scale = "medium", returnclass = "sf")
scotland_map <- uk %>% 
  filter(admin == "United Kingdom") %>%
  st_crop(xmin = -8, xmax = -1, ymin = 54, ymax = 60)

##### Plot #####
ggplot() +
  geom_sf(data = scotland_map, fill = "dodgerblue3", colour = "black")+
  geom_sf(data = other_sites, colour = "black", size = 2, alpha = 0.1) +
  geom_sf(data = fw_sf, colour = "red", size = 3) +
  coord_sf(xlim = c(-8, -1), ylim = c(54, 60)) +
  theme_void() +
  labs(
    title = "Scottish Air Quality Monitoring Sites",
  )

