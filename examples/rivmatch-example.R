# Comprehensive example usage:
source("rivmatch.R")
library(sf)
library(ggplot2)

# Create the first spatial object (sf1) with names and coordinates representing data collection points
sf1 <- st_as_sf(
  data.frame(
    id = 1:6,
    name = c("Alice Creek", NA, "Charlie Creek", "David Brook", "DONKEY Creek", "Frank Creek"),
    lon = c(0.5, 1.1, 2.3, 3, 1.5, 3),
    lat = c(-1.4, 0.9, 1.2, 1, -0.7, -1.1)
  ),
  coords = c("lon", "lat"),
  crs = 4326
)

# Create the second spatial object (sf2) as a river system with tributaries flowing into a main river
sf2 <- st_as_sf(
  data.frame(
    id = 1:4,
    name = c("ROCK River", "Charley Creek", "Frank Creek", "Donkey Creek"),
    wkt = c(
      "LINESTRING (0 2, 1 1, 2 0, 3 -1)",   # Rock River, flowing from top-left to lower-right
      "LINESTRING (2 0, 2.5 1, 3 2)",       # Charlene Creek, flowing into Rock River
      "LINESTRING (3 -1, 3.5 0, 4 1)",      # Frank Creek, flowing into Rock River
      "LINESTRING (0 -2, 1 -1, 2 0, 3 -1, 4 -2)" # Main River, connecting tributaries
    )
  ),
  wkt = "wkt",
  crs = 4326
)

# Run rivmatch to match data points to the river system
result <- rivmatch(sf1, sf2, "name", searchdist = 1000000) # 1,000,000 meters search distance
print(result)

# VIEW ORIGINAL LOCATIONS
sf1 %>%
  ggplot() +
  geom_sf() +
  geom_sf_text(aes(label = name)) +
  geom_sf(data = sf2, color = "blue", size = 1) +
  geom_sf_text(data = sf2, aes(label = name), color="blue", size=2)

# VIEW Updated Object
sf1 %>%
  ggplot() +
  geom_sf(data = sf2, color = "blue", size = 1) +
  geom_sf_text(data = sf2, aes(label = name), color="blue", size=2)+ 
  geom_sf_text(data = result, aes(label = name)) +
  geom_sf(data = result, aes(color = match, size = match))









