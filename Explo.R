#Outliers ----
data$fare_amount <- abs(data$fare_amount)
data$total_amount <- abs(data$total_amount)
data$tip_amount <- abs(data$tip_amount)

boxplot(data$tip_amount)
tip_outliers <- data[data$tip_amount >= 130,] 
tip_outliers_code <- rownames(tip_outliers)
data <- data[!rownames(data) %in% tip_outliers_code, ]

flipped_readings <- data$fare_amount < data$tip_amount
table(flipped_readings)

flipped_fares <- data[flipped_readings,]$fare_amount
flipped_tips <- data[flipped_readings,]$tip_amount

data[flipped_readings,"fare_amount"] <- flipped_tips
data[flipped_readings,"tip_amount"] <- flipped_fares
#Tip Percentage ----
tip_percentage <- data$tip_amount/data$total_amount *100
data$tip_percentage <- round(tip_percentage,2)

perc.PU.tip <- data %>%
  group_by(PULocationID) %>%   # Group by location ID
  summarize(tip.perc = median(tip_percentage,na.rm = TRUE), .groups = "drop") # Use median for robustness

perc.PUnotclustered <- setdiff(1:263,levels(data$PULocationID))
perc.PU_nycmap_ordered <- nycmap_ordered[!(nycmap_ordered$objectid %in% perc.PUnotclustered),]#take out zero depa


noperc.PU <- which(table(data$PULocationID)==0)
perc.PU_nycmap_ordered <- perc.PU_nycmap_ordered[!(perc.PU_nycmap_ordered$objectid %in% noperc.PU),]

perc.PU_nyc_map_indexes <- perc.PU_nycmap_ordered$location_id
perc.PU.tip_indexes <- perc.PU.tip$PULocationID
perc.PU_indexes <- as.numeric(intersect(perc.PU_nyc_map_indexes,perc.PU.tip_indexes))


perc.PU.nycmap <- perc.PU_nycmap_ordered[(perc.PU_nycmap_ordered$objectid %in% perc.PU_indexes), ]
perc.PU.mediantips <- perc.PU.tip[(perc.PU.tip$PULocationID %in% perc.PU_indexes), ]
set.seed(1)
fit_kmeans <- kmeans(perc.PU.mediantips$tip.perc, centers = 3) # Cluster based on mean_tip

# Add cluster labels to the data
perc.PU.mediantips$cluster <- fit_kmeans$cluster

### Plot ----
ggplot(perc.PU.nycmap) +
  annotation_custom(background_image ) +
  geom_sf(aes(fill = factor(perc.PU.mediantips$cluster)), color = "white", size = 0.2) +  # Use factor() for discrete scale
  scale_fill_manual(
    values = c("gray", "gold", "forestgreen"),  # Assign specific colors for each cluster
    name = NULL,  # Legend title,
    labels = c("No tip", "High tip", "Average tip"),
    
  ) +
  labs(
    title = "NYC Taxi Zones -- Pickup tip percentage",
    caption = "Source: NYC Open Data"
  ) +
  theme_minimal() +
  theme(
    plot.background = element_rect(fill = "transparent", color = NA),
    panel.background = element_rect(fill = "white", color = NA),   # Keep panel background white
    legend.background = element_rect(fill = "white", size = 0.1),              # Keep legend background white
    legend.position =  c(0.093, 0.93),
    text = element_text(color = "black"),                          # Black text for better readability
    axis.text = element_text(color = "black"),
    axis.title = element_text(color = "black"),
    legend.text = element_text(color = "black", size = 10),
    plot.title = element_text(color = "black", size = 12, face = "bold"),
    panel.grid = element_blank()
  )



perc.PU.mediantips$name <- perc.PU.nycmap$zone
cl1tips <- unlist(perc.PU.mediantips[perc.PU.mediantips$cluster == 1, 2])
cl2tips <- unlist(perc.PU.mediantips[perc.PU.mediantips$cluster == 2, 2])
cl3tips <- unlist(perc.PU.mediantips[perc.PU.mediantips$cluster == 3, 2])

data$passenger_count <- as.factor(data$passenger_count)
table(data$passenger_count)
hist(as.numeric(data$passenger_count))


#OD matrices:
library(dplyr)
library(tidyr)
library(ggplot2)
library(viridis)

# Step 1: Define all possible location IDs (1 to 263)
all_ids <- 1:263

# Step 2: Create the complete grid of all possible combinations
od_grid <- expand.grid(PULocationID = all_ids, DOLocationID = all_ids)

# Step 3: Correctly count occurrences of each pair in the original dataset
od_counts <- OD_data %>%
  group_by(PULocationID, DOLocationID) %>%
  summarise(n = n(), .groups = "drop")  # Count occurrences

# Step 4: Join the grid with the counts, ensuring all combinations are present
od_full <- od_grid %>%
  left_join(od_counts, by = c("PULocationID", "DOLocationID")) %>%
  mutate(n = replace_na(n, 0))  # Fill missing counts with 0

# Step 5: Add human-readable names using `nyc_legend`
nyc_legend <- nyc_legend %>%
  distinct(location_id, .keep_all = TRUE)  # Remove duplicates in the legend

od_full <- od_full %>%
  left_join(nyc_legend, by = c("PULocationID" = "location_id")) %>%
  rename(OriginName = zone) %>%
  left_join(nyc_legend, by = c("DOLocationID" = "location_id")) %>%
  rename(DestinationName = zone)

# Step 6: Apply log10 transformation
od_full <- od_full %>%
  mutate(log_n = log10(n + 1))  # Apply log10 transformation to avoid log(0)

# Step 7: Create a heatmap visualization
heatmap_plot <- ggplot(od_full, aes(x = DestinationName, y = OriginName, fill = log_n)) +
  geom_tile(color = "black") +  # Add gridlines
  scale_fill_viridis(option = "magma", name = "Log10(Trips)") +  # Viridis palette with log10 scale
  labs(
    title = "NYC Origin-Destination Matrix Heatmap (Log10 Scale)",
    x = "Destination Zone",
    y = "Origin Zone"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    axis.text.x = element_text(angle = 90, hjust = 1, size = 7),  # Rotate and shrink x-axis labels
    axis.text.y = element_text(size = 7),  # Shrink y-axis labels
    plot.title = element_text(hjust = 0.5, size = 14),  # Centered title
    legend.position = "right",
    plot.background = element_rect(fill = "white", color = NA),  # Set plot background to white
    panel.background = element_rect(fill = "white", color = NA),  # Set panel background to white
    panel.grid.major = element_blank(),  # Optionally remove major gridlines
    panel.grid.minor = element_blank()   # Optionally remove minor gridlines
  )

# Step 8: Save the heatmap at high resolution
ggsave(
  filename = "NYC_OD_matrix_with_log10_labels.png",
  plot = heatmap_plot,
  width = 50,  # Large width for 263 locations
  height = 50,  # Large height for 263 locations
  dpi = 300,  # High resolution
  limitsize = F
)
