testdf <- DONOTTOUCH

library(dplyr)
quartieri <- data.frame(boroughs,nyc_map$zone)

testdf <- testdf %>%
  left_join(quartieri, by = c("PULocationID" = "location_id")) %>%
  rename(pickup_borough = borough)

# For drop-off borough:
testdf <- testdf %>%
  left_join(quartieri, by = c("DOLocationID" = "location_id")) %>%
  rename(dropoff_borough = borough)
library(ggplot2)
library(sf)
library(sf)
library(ggplot2)

# Load GeoJSON file (do NOT convert to a data frame!)
nyc_geo <- read_sf("NYC Taxi Zones.geojson")
nyc_geo$location_id <- as.numeric(nyc_geo$location_id)

# Extract centroids for labeling
nyc_geo$centroid <- st_centroid(nyc_geo$geometry)

# Convert centroids to a data frame
centroids_df <- as.data.frame(st_coordinates(nyc_geo$centroid))
centroids_df$location_id <- nyc_geo$location_id  # Adjust column name if necessary

# Plot the zones and annotate with IDs
ggplot() +
  geom_sf(data = nyc_geo, fill = "lightblue", color = "black", alpha = 0.5) +  # Plot zones
  geom_text(data = centroids_df, aes(x = X, y = Y, label = location_id), 
            size = 2, color = "black", hjust = 0.5, vjust = -0.5) +
  theme_minimal()

unexp <- sort(c(10,215,130,28,134,93,56))
unexp_data <- testdf[testdf$PULocationID %in% unexp,c(9,10,15,23,25)]

#10 - Baisley Park ----
unexp_data.10 <- testdf[testdf$PULocationID == 10,c(9,10,15,23,25)]

dropoff_counts.10 <- unexp_data.10 %>%
  group_by(DOLocationID) %>%
  summarise(trip_count.10 = n())

# Merge trip counts with NYC map (matching on location ID)
nyc_geo <- nyc_geo %>%
  left_join(dropoff_counts.10, by = c("location_id" = "DOLocationID"))

# Replace NA with 0 (locations with no trips should be 0)
nyc_geo$trip_count.10[is.na(nyc_geo$trip_count.10)] <- 0

pickup_location <- nyc_geo %>% filter(location_id == 10)
pickup_centroid <- st_coordinates(st_centroid(pickup_location$geometry))

# Plot NYC map with dropoff frequencies + red dot for pickup location
ggplot() +
  # Base map with drop-off trip counts
  geom_sf(data = nyc_geo, aes(fill = trip_count.10), color = "black", alpha = 0.8) +
  # Red dot at Pickup Location ID = 10
  geom_point(aes(x = pickup_centroid[1], y = pickup_centroid[2]), 
             color = "red", size = 2) +
  # Color scale
  scale_fill_viridis_c(option = "plasma", trans = "log", name = "Trip Count") +
  theme_minimal() +
  labs(title = "NYC Dropoff Locations from Baisley Park")

#28 - Briarwood/Jamaica Hills ----
unexp_data.28 <- testdf[testdf$PULocationID == 28,c(9,10,15,23,25)]

dropoff_counts.28 <- unexp_data.28 %>%
  group_by(DOLocationID) %>%
  summarise(trip_count.28 = n())

# Merge trip counts with NYC map (matching on location ID)
nyc_geo <- nyc_geo %>%
  left_join(dropoff_counts.28, by = c("location_id" = "DOLocationID"))

# Replace NA with 0 (locations with no trips should be 0)
nyc_geo$trip_count.28[is.na(nyc_geo$trip_count.28)] <- 0

pickup_location <- nyc_geo %>% filter(location_id == 28)
pickup_centroid <- st_coordinates(st_centroid(pickup_location$geometry))

# Plot NYC map with dropoff frequencies + red dot for pickup location
ggplot() +
  # Base map with drop-off trip counts
  geom_sf(data = nyc_geo, aes(fill = trip_count.28), color = "black", alpha = 0.8) +
  # Red dot at Pickup Location ID = 10
  geom_point(aes(x = pickup_centroid[1], y = pickup_centroid[2]), 
             color = "red", size = 2) +
  # Color scale
  scale_fill_viridis_c(option = "plasma", trans = "log", name = "Trip Count") +
  theme_minimal() +
  labs(title = "NYC Dropoff Locations from Briarwood - Jamaica Hills")

#56 - Corona ----
unexp_data.56 <- testdf[testdf$PULocationID == 56,c(9,10,15,23,25)]

dropoff_counts.56 <- unexp_data.56 %>%
  group_by(DOLocationID) %>%
  summarise(trip_count.56 = n())

# Merge trip counts with NYC map (matching on location ID)
nyc_geo <- nyc_geo %>%
  left_join(dropoff_counts.56, by = c("location_id" = "DOLocationID"))

# Replace NA with 0 (locations with no trips should be 0)
nyc_geo$trip_count.56[is.na(nyc_geo$trip_count.56)] <- 0

pickup_location <- nyc_geo %>% filter(objectid == 56)
pickup_centroid <- st_coordinates(st_centroid(pickup_location$geometry))

# Plot NYC map with dropoff frequencies + red dot for pickup location
ggplot() +
  # Base map with drop-off trip counts
  geom_sf(data = nyc_geo, aes(fill = trip_count.56), color = "black", alpha = 0.8) +
  # Red dot at Pickup Location ID = 10
  geom_point(aes(x = pickup_centroid[1], y = pickup_centroid[2]), 
             color = "red", size = 2) +
  # Color scale
  scale_fill_viridis_c(option = "plasma", trans = "log", name = "Trip Count") +
  theme_minimal() +
  labs(title = "NYC Dropoff Locations from Corona")

#93 - Flushing Meadows-Corona Park ----
unexp_data.93 <- testdf[testdf$PULocationID == 93,c(9,10,15,23,25)]

dropoff_counts.93 <- unexp_data.93 %>%
  group_by(DOLocationID) %>%
  summarise(trip_count.93 = n())

# Merge trip counts with NYC map (matching on location ID)
nyc_geo <- nyc_geo %>%
  left_join(dropoff_counts.93, by = c("location_id" = "DOLocationID"))

# Replace NA with 0 (locations with no trips should be 0)
nyc_geo$trip_count.93[is.na(nyc_geo$trip_count.93)] <- 0

pickup_location <- nyc_geo %>%
  filter(location_id == 93)
pickup_location <- nyc_geo %>% filter(location_id == 93)
pickup_centroid <- st_coordinates(st_centroid(pickup_location$geometry))

# Plot NYC map with dropoff frequencies + red dot for pickup location
ggplot() +
  # Base map with drop-off trip counts
  geom_sf(data = nyc_geo, aes(fill = trip_count.93), color = "black", alpha = 0.8) +
  # Red dot at Pickup Location ID = 10
  geom_point(aes(x = pickup_centroid[1], y = pickup_centroid[2]), 
             color = "red", size = 2) +
  # Color scale
  scale_fill_viridis_c(option = "plasma", trans = "log", name = "Trip Count") +
  theme_minimal() +
  labs(title = "NYC Dropoff Locations from
       Flushing Meadows-Corona Park")


#130 - Jamaica ----
unexp_data.130 <- testdf[testdf$PULocationID == 130,c(9,10,15,23,25)]

dropoff_counts.130 <- unexp_data.130 %>%
  group_by(DOLocationID) %>%
  summarise(trip_count.130 = n())

# Merge trip counts with NYC map (matching on location ID)
nyc_geo <- nyc_geo %>%
  left_join(dropoff_counts.130, by = c("location_id" = "DOLocationID"))

# Replace NA with 0 (locations with no trips should be 0)
nyc_geo$trip_count.130[is.na(nyc_geo$trip_count.130)] <- 0

pickup_location <- nyc_geo %>%
  filter(location_id == 130)
pickup_location <- nyc_geo %>% filter(location_id == 130)
pickup_centroid <- st_coordinates(st_centroid(pickup_location$geometry))

# Plot NYC map with dropoff frequencies + red dot for pickup location
ggplot() +
  # Base map with drop-off trip counts
  geom_sf(data = nyc_geo, aes(fill = trip_count.130), color = "black", alpha = 0.8) +
  # Red dot at Pickup Location ID = 10
  geom_point(aes(x = pickup_centroid[1], y = pickup_centroid[2]), 
             color = "red", size = 2) +
  # Color scale
  scale_fill_viridis_c(option = "plasma", trans = "log", name = "Trip Count") +
  theme_minimal() +
  labs(title = "NYC Dropoff Locations from Jamaica")

#133 - Kew Gardens ----
unexp_data.134 <- testdf[testdf$PULocationID == 134,c(9,10,15,23,25)]

dropoff_counts.134 <- unexp_data.134 %>%
  group_by(DOLocationID) %>%
  summarise(trip_count.134 = n())

# Merge trip counts with NYC map (matching on location ID)
nyc_geo <- nyc_geo %>%
  left_join(dropoff_counts.134, by = c("location_id" = "DOLocationID"))

# Replace NA with 0 (locations with no trips should be 0)
nyc_geo$trip_count.134[is.na(nyc_geo$trip_count.134)] <- 0

pickup_location <- nyc_geo %>%
  filter(location_id == 134)
pickup_location <- nyc_geo %>% filter(location_id == 134)
pickup_centroid <- st_coordinates(st_centroid(pickup_location$geometry))

# Plot NYC map with dropoff frequencies + red dot for pickup location
ggplot() +
  # Base map with drop-off trip counts
  geom_sf(data = nyc_geo, aes(fill = trip_count.134), color = "black", alpha = 0.8) +
  # Red dot at Pickup Location ID = 10
  geom_point(aes(x = pickup_centroid[1], y = pickup_centroid[2]), 
             color = "red", size = 2) +
  # Color scale
  scale_fill_viridis_c(option = "plasma", trans = "log", name = "Trip Count") +
  theme_minimal() +
  labs(title = "NYC Dropoff Locations from Kew Gardens")


#215 - South Jamaica ----
unexp_data.215 <- testdf[testdf$PULocationID == 215,c(9,10,15,23,25)]

dropoff_counts.215 <- unexp_data.215 %>%
  group_by(DOLocationID) %>%
  summarise(trip_count.215 = n())

# Merge trip counts with NYC map (matching on location ID)
nyc_geo <- nyc_geo %>%
  left_join(dropoff_counts.215, by = c("location_id" = "DOLocationID"))

# Replace NA with 0 (locations with no trips should be 0)
nyc_geo$trip_count.215[is.na(nyc_geo$trip_count.215)] <- 0

pickup_location <- nyc_geo %>%
  filter(location_id == 215)
pickup_location <- nyc_geo %>% filter(location_id == 215)
pickup_centroid <- st_coordinates(st_centroid(pickup_location$geometry))

# Plot NYC map with dropoff frequencies + red dot for pickup location
ggplot() +
  # Base map with drop-off trip counts
  geom_sf(data = nyc_geo, aes(fill = trip_count.215), color = "black", alpha = 0.8) +
  # Red dot at Pickup Location ID = 10
  geom_point(aes(x = pickup_centroid[1], y = pickup_centroid[2]), 
             color = "red", size = 2) +
  # Color scale
  scale_fill_viridis_c(option = "plasma", trans = "log", name = "Trip Count") +
  theme_minimal() +
  labs(title = "NYC Dropoff Locations from South Jamaica")

#154 - Marine Park/Floyd Bennett Field ----
unexp_data.154 <- testdf[testdf$PULocationID == 154,c(9,10,15,23,25)]

dropoff_counts.154 <- unexp_data.154 %>%
  group_by(DOLocationID) %>%
  summarise(trip_count.154 = n())

# Merge trip counts with NYC map (matching on location ID)
nyc_geo <- nyc_geo %>%
  left_join(dropoff_counts.154, by = c("location_id" = "DOLocationID"))

# Replace NA with 0 (locations with no trips should be 0)
nyc_geo$trip_count.154[is.na(nyc_geo$trip_count.154)] <- 0

pickup_location <- nyc_geo %>%
  filter(location_id == 154)
pickup_location <- nyc_geo %>% filter(location_id == 154)
pickup_centroid <- st_coordinates(st_centroid(pickup_location$geometry))

# Plot NYC map with dropoff frequencies + red dot for pickup location
ggplot() +
  # Base map with drop-off trip counts
  geom_sf(data = nyc_geo, aes(fill = trip_count.154), color = "black", alpha = 0.8) +
  # Red dot at Pickup Location ID = 10
  geom_point(aes(x = pickup_centroid[1], y = pickup_centroid[2]), 
             color = "red", size = 2) +
  # Color scale
  scale_fill_viridis_c(option = "plasma", trans = "log", name = "Trip Count") +
  theme_minimal() +
  labs(title = "NYC Dropoff Locations from Marine Park/Floyd Bennett Field")


#194 - Randalls Island ----
unexp_data.194 <- testdf[testdf$PULocationID == 194,c(9,10,15,23,25)]

dropoff_counts.194 <- unexp_data.194 %>%
  group_by(DOLocationID) %>%
  summarise(trip_count.194 = n())

# Merge trip counts with NYC map (matching on location ID)
nyc_geo <- nyc_geo %>%
  left_join(dropoff_counts.194, by = c("location_id" = "DOLocationID"))

# Replace NA with 0 (locations with no trips should be 0)
nyc_geo$trip_count.194[is.na(nyc_geo$trip_count.194)] <- 0

pickup_location <- nyc_geo %>%
  filter(location_id == 194)
pickup_location <- nyc_geo %>% filter(location_id == 194)
pickup_centroid <- st_coordinates(st_centroid(pickup_location$geometry))

# Plot NYC map with dropoff frequencies + red dot for pickup location
ggplot() +
  # Base map with drop-off trip counts
  geom_sf(data = nyc_geo, aes(fill = trip_count.194), color = "black", alpha = 0.8) +
  # Red dot at Pickup Location ID = 10
  geom_point(aes(x = pickup_centroid[1], y = pickup_centroid[2]), 
             color = "red", size = 2) +
  # Color scale
  scale_fill_viridis_c(option = "plasma", trans = "log", name = "Trip Count") +
  theme_minimal() +
  labs(title = "NYC Dropoff Locations from Randalls Island")

