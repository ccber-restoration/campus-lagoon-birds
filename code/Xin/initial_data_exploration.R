# The purpose of the script is to demonstrate some basic ways of working with spatial data in R and to begin to explore the bird data set

# initially drafted by Francis Joyce, 2026-10-08

# 1. Set up ----

## 1.1 load packages ----

library(tidyverse) # general use

library(sf) # simple features package for vector data

library(mapview) # simple interactive maps

# installing more packages!
# install.packages(c("gstat", "stars"))

library(gstat) 

library(stars) 


# 2. Load data ----


# load combined data for 2018-2020
survey_data_2018_2020 <- read_csv("data/Combined_2018_2020.csv") |> 
  filter(!is.na(latitude))

# checking stuff

# check column names 
names(survey_data_2018_2020)

# see column types and a sample of the data values
glimpse(survey_data_2018_2020)


# this converts the dataframe to a spatial (simple features) object
survey_data_2018_2020_sf <- st_as_sf(survey_data_2018_2020, 
                                     coords = c("longitude", "latitude"),
                                     crs = 4326 )


# summarize observations by substrate
summary_substrate <- survey_data_2018_2020_sf |> 
  group_by(substrate) |> 
  summarize(n = n()) |> 
  arrange(n)

# Filtering out flyovers
survey_data_no_flyovers_2018_2020_sf <- survey_data_2018_2020_sf %>% 
  # filtering out flyovers and "air," assuming most "air" were actually flyovers
  filter(is.na(substrate) | substrate != "Flyover" & substrate !="Air") 
    
# after filtering out flyover and "air" observations, re-check which substrates are included:
unique(survey_data_no_flyovers_2018_2020_sf$substrate)

# check on map 
mapview(survey_data_no_flyovers_2018_2020_sf, map.type = "Esri.WorldImagery")

#Projecting the Bird observations
survey_data_projection <- survey_data_no_flyovers_2018_2020_sf |>
  st_transform(crs = 32611)

# Check the coordinate system
st_crs(survey_data_projection)

# Filter to just Shorebirds
shorebirds_2018_2020_sf <- survey_data_no_flyovers_2018_2020_sf %>% 
  # example filtering by species
  filter(general_type == "Shorebirds")

mapview(shorebirds_2018_2020_sf, map.type = "Esri.WorldImagery")
# ~3 shorebirds in middle of lagoon, but had not been recorded with substrate = flyover or air

# check shorebird subset summary
summary(shorebirds_2018_2020_sf)


# Filter to just Waders: Herons, Egrets, Ibis
waders_2018_2020_sf <- survey_data_no_flyovers_2018_2020_sf %>% 
  # example filtering by species
  filter(general_type == "Herons, Egrets, Ibis")

# check map
mapview(waders_2018_2020_sf, map.type = "Esri.WorldImagery")

# Filter to just Waterfowl (Ducks, Geese, and Other Swimming Birds)
waterfowl_2018_2020_sf <- survey_data_no_flyovers_2018_2020_sf %>% 
  # example filtering by species
  filter(general_type == "Waterfowl & Friends")

mapview(waterfowl_2018_2020_sf, map.type = "Esri.WorldImagery")

# Filter to just Cormorants
cormorants_2018_2020_sf <- survey_data_no_flyovers_2018_2020_sf %>% 
  # example filtering by species
  filter(general_type == "Cormorants")

mapview(cormorants_2018_2020_sf, map.type = "Esri.WorldImagery")

# Filter to just Kingfishers
kingfishers_2018_2020_sf <- survey_data_no_flyovers_2018_2020_sf %>% 
  # example filtering by species
  filter(general_type == "Kingfishers")

mapview(kingfishers_2018_2020_sf, map.type = "Esri.WorldImagery")

# Filter to just Gulls & Terns
gullandterns_2018_2020_sf <- survey_data_no_flyovers_2018_2020_sf %>% 
  # example filtering by species
  filter(general_type == "Gulls & Terns")

mapview(gullandterns_2018_2020_sf, map.type = "Esri.WorldImagery")

# Next steps:

#Management Steps
management_area <- read_sf("data/management_areas/CCBER_Work_Areas.gpkg")

mapview(management_area, map.type = "Esri.WorldImagery")

#Polygon -> Projecting the Management Area

cl_polygon <- management_area |> 
  filter(Site_Name == "Campus_Lagoon")

cl_polygon_projection <- st_transform(cl_polygon, crs = 32611) 

mapview(cl_polygon_projection, map.type = "Esri.WorldImagery")

# Creating a 5m buffer
cl_buffer <- cl_polygon_projection |>
  st_zm() |>
  st_buffer(dist = 5)

# View the buffered lagoon boundary
mapview(cl_buffer, map.type = "Esri.WorldImagery")

# polygon currently excludes the quarry.
#reproject survey data, upstream before filtering the guilds, reproject all of the survey data then filter. 

# Clip points to the perimeter of the lagoon (exclude upland observations), with a buffer (distance TBD, but maybe ~ 5 m). This will require projecting first.

#Project it 

# Then, once you have a filtered point data set, you could rasterize the data or do some interpolation (kriging) to make inferences about the entire study area.

#epsg.io

#Clipping bird observation to the lagoon 

# Keep observations within the buffered lagoon
birds_lagoon <- survey_data_projection |>
  st_filter(cl_buffer)

#Checking
mapview(cl_buffer, map.type = "Esri.WorldImagery")

mapview(birds_lagoon, map.type = "Esri.WorldImagery")
  
# Filtering to shorebirds within the lagoon.
shorebirds_lagoon <- birds_lagoon |>
  filter(general_type == "Shorebirds")
  
# Checking and Visualizing
mapview(cl_buffer, alpha.regions = 0.2) +
  mapview(shorebirds_lagoon)

# Creating a raster template for the lagoon
template_grid <- st_as_stars(
  st_bbox(cl_buffer),
  dx = 10,
  dy = 10,
  values = 0
)


# Convert shorebird counts to raster cells
shorebird_raster <- st_rasterize(
  shorebirds_lagoon["count"],
  dx= 10,
  dy= 10
)

#need to figure out what "count" actually is. is it 60 across 3 years of monthly data?

# Plot the raster
mapview(shorebird_raster, map.type = "Esri.WorldImagery")

#Loading polygon zones from QGIS 
lagoon_zones <- st_read(
  "code/Xin/Campus_Lagoon_Zones.gpkg",
  layer = "Campus_Lagoon_Zones"
) |>
  st_transform(crs = 32611) |>
  st_make_valid()


#zone summaries
lagoon_zones |>
  st_drop_geometry() |>
  select(zone_id, zone_name)

#checking zones 
mapview(
  lagoon_zones,
  map.type = "Esri.WorldImagery",
  alpha.regions = 0.4
)

#Loading Polyline from QGIS
shoreline_length <- st_read(
  "code/Xin/Shoreline_Length.gpkg",
  layer = "shoreline_length"
) |>
  st_transform(crs = 32611)

#Recalculating the lengths of lines after projection, in metres

shoreline_length$length_m <- as.numeric(
  st_length(shoreline_length)
)

# Check the shoreline data
shoreline_length |>
  st_drop_geometry() |>
  print()

# 3.3 Filter bird functional groups ----

# GOH - Use existing reprojected observations,
# not birds_lagoon, which excludes the quarry.

focal_groups <- c(
  "Shorebirds",
  "Herons, Egrets, Ibis",
  "Cormorants",
  "Kingfishers",
  "Gulls & Terns"
)

birds_focal <- survey_data_projection |>
  filter(general_type %in% focal_groups) |>
  mutate(obs_id = row_number())

# Check observations by functional group
birds_focal |>
  st_drop_geometry() |>
  count(general_type)

# Visualize focal groups
mapview(
  birds_focal,
  zcol = "general_type",
  map.type = "Esri.WorldImagery"
)

# 3.4 Assign bird observations to zones ----

# Spatial join:
# Each bird receives the zone_id and zone_name
# of the polygon in which it is located.

birds_by_zone <- st_join(
  birds_focal,
  lagoon_zones |>
    select(zone_id, zone_name),
  join = st_intersects,
  left = TRUE
)

#filtering bird observations inside zones
birds_inside <- birds_by_zone |>
  filter(!is.na(zone_id))

#filtering bird observations outside zones
birds_outside <- birds_by_zone |>
  filter(is.na(zone_id))

#checking
nrow(birds_inside)
nrow(birds_outside)
#checking "outside"
birds_outside |>
  st_drop_geometry() |>
  count(general_type)

#visualising birds outside
mapview(
  birds_outside,
  map.type = "Esri.WorldImagery"
)

#visualising birds inside 
mapview(
  birds_inside,
  map.type = "Esri.WorldImagery"
)
# 3.6 Summarize counts by functional group and zone ----

# Check what the count variable contains
summary(birds_inside$count)

if (!is.numeric(birds_inside$count)) {
  stop("The count variable must be numeric.")
}

if (anyNA(birds_inside$count)) {
  warning("Some count values are missing. Check before interpreting totals.")
}

# Sum counts within each zone and functional group

bird_zone_counts <- birds_inside |>
  st_drop_geometry() |>
  group_by(zone_id, general_type) |>
  summarize(
    n_observations = n(),
    total_birds = sum(count, na.rm = TRUE),
    .groups = "drop"
  )

print(bird_zone_counts)

# 3.7 Standardize by shoreline length ----
shoreline_by_zone <- shoreline_length |>
  st_drop_geometry() |>
  group_by(zone_id) |>
  summarize(
    total_length_m = sum(length_m, na.rm = TRUE),
    .groups = "drop"
  )

# Check results
print(shoreline_by_zone)

# Density measure = recorded bird count
# divided by eligible shoreline length.
# Expressed as birds per 100 metres.

bird_zone_density <- expand_grid(
  zone_id = lagoon_zones$zone_id,
  general_type = focal_groups
) |>
  left_join(
    st_drop_geometry(lagoon_zones) |>
      select(zone_id, zone_name),
    by = "zone_id"
  ) |>
  left_join(
    bird_zone_counts,
    by = c("zone_id", "general_type")
  ) |>
  left_join(
    shoreline_by_zone,
    by = "zone_id"
  ) |>
  mutate(
    n_observations = replace_na(n_observations, 0L),
    total_birds = replace_na(total_birds, 0),
    birds_per_100m = if_else(
      !is.na(total_length_m) & total_length_m > 0,
      total_birds / total_length_m * 100,
      NA_real_
    )
  ) |>
  select(
    zone_id,
    zone_name,
    general_type,
    n_observations,
    total_birds,
    total_length_m,
    birds_per_100m
  ) |>
  arrange(zone_id, general_type)

# View results
print(bird_zone_density, n = Inf)

# 3.8 Visualize functional group densities ----

ggplot(
  bird_zone_density,
  aes(
    x = zone_name,
    y = birds_per_100m,
    fill = general_type
  )
) +
  geom_col(
    position = "dodge",
    na.rm = TRUE
  ) +
  labs(
    title = "Bird Abundance by Shoreline Zone",
    subtitle = "UCSB Campus Lagoon, 2018-2020",
    x = "Zone",
    y = "Recorded birds per 100 m shoreline",
    fill = "Functional Group"
  ) +
  theme_minimal() +
  theme(
    axis.text.x = element_text(
      angle = 45,
      hjust = 1
    )
  )

# 5. Final Shoreline Analysis 

# 5.1 Combine shoreline lengths 

# Original shoreline layer already loaded as shoreline_length

shoreline_length$length_m <- as.numeric(
  st_length(shoreline_length)
)

# Import new interior shoreline
shoreline_interior <- st_read(
  "code/Xin/Interior_Shoreline_Length.gpkg"
) |>
  st_transform(crs = 32611)

shoreline_interior$zone_id <- "Z05"

shoreline_interior$length_m <- as.numeric(
  st_length(shoreline_interior)
)

# Combine original zones and interior shoreline
shoreline_combined <- bind_rows(
  shoreline_length |>
    filter(zone_id != "Z05") |>
    st_drop_geometry() |>
    select(zone_id, length_m),
  
  shoreline_interior |>
    st_drop_geometry() |>
    select(zone_id, length_m)
)

# Total length per zone
shoreline_by_zone <- shoreline_combined |>
  group_by(zone_id) |>
  summarize(
    total_length_m = sum(length_m),
    .groups = "drop"
  )

print(shoreline_by_zone)


# 5.2 Update polygon zones ----

lagoon_zones <- st_read(
  "code/Xin/Campus_Lagoon_Zones.gpkg",
  layer = "Campus_Lagoon_Zones"
) |>
  st_transform(crs = 32611) |>
  st_make_valid() |>
  select(zone_id, zone_name) |>
  group_by(zone_id, zone_name) |>
  summarize(do_union = TRUE, .groups = "drop")


# 5.3 Filter functional groups ----

# Keep the three focal groups for the analysis
focal_groups <- c(
  "Shorebirds",
  "Herons, Egrets, Ibis",
  "Gulls & Terns"
)

birds_focal <- survey_data_projection |>
  filter(general_type %in% focal_groups) |>
  mutate(obs_id = row_number())

# Assign bird observations to zones
birds_by_zone <- st_join(
  birds_focal,
  lagoon_zones,
  join = st_intersects,
  left = TRUE
)

# Check overlapping zone assignments
if (anyDuplicated(birds_by_zone$obs_id)) {
  stop("Some birds were assigned to multiple zones.")
}

birds_inside <- birds_by_zone |>
  filter(!is.na(zone_id))

# Check observations falling outside zones
birds_outside <- birds_by_zone |>
  filter(is.na(zone_id))

birds_outside |>
  st_drop_geometry() |>
  count(general_type) |>
  print()

# Check bird count data
if (!is.numeric(birds_inside$count) ||
    anyNA(birds_inside$count)) {
  stop("Check the count column for missing/non-numeric values.")
}


# 5.4 Calculate average birds per survey ----

# Assumes 36 comparable surveys in each zone
n_surveys <- 36

bird_zone_counts <- birds_inside |>
  st_drop_geometry() |>
  group_by(zone_id, general_type) |>
  summarize(
    total_birds = sum(count),
    .groups = "drop"
  )

# Combine bird counts and shoreline lengths
bird_zone_density <- expand_grid(
  zone_id = lagoon_zones$zone_id,
  general_type = focal_groups
) |>
  left_join(
    st_drop_geometry(lagoon_zones),
    by = "zone_id"
  ) |>
  left_join(
    bird_zone_counts,
    by = c("zone_id", "general_type")
  ) |>
  left_join(
    shoreline_by_zone,
    by = "zone_id"
  ) |>
  mutate(
    total_birds = replace_na(total_birds, 0),
    
    # Average recorded birds per survey
    mean_birds_survey = total_birds / n_surveys,
    
    # Average birds per 100m per survey
    birds_per_100m_survey = if_else(
      !is.na(total_length_m) & total_length_m > 0,
      mean_birds_survey / total_length_m * 100,
      NA_real_
    )
  ) |>
  arrange(zone_id, general_type)

print(bird_zone_density, n = Inf)


# 5.5 Bar Chart ----

bar_chart <- ggplot(
  bird_zone_density,
  aes(
    x = zone_name,
    y = birds_per_100m_survey,
    fill = general_type
  )
) +
  geom_col(position = "dodge", na.rm = TRUE) +
  labs(
    title = "Bird Abundance by Shoreline Zone",
    subtitle = "UCSB Campus Lagoon, 2018-2020",
    x = "Zone",
    y = "Mean recorded birds per 100 m per survey",
    fill = "Functional Group",
    caption = "Assumes 36 comparable surveys per zone"
  ) +
  theme_minimal() +
  theme(
    axis.text.x = element_text(
      angle = 45,
      hjust = 1
    )
  )

print(bar_chart)

# Save results
write_csv(
  bird_zone_density,
  "code/Xin/bird_zone_density_final.csv"
)

ggsave(
  "code/Xin/bird_zone_bar_chart.png",
  plot = bar_chart,
  width = 10,
  height = 7,
  dpi = 300
)


