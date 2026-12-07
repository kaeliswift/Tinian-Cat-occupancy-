# Read in required packages ###########################
library(tidyverse) 
library(readxl) 
library(janitor) 
library(stringr)
library(hms)
library(lubridate)
library(ggplot2)
library(dplyr)
library(unmarked)
library(purrr)
library(sf)
library(terra)

# Step 1: Import the data ##############################
# 1A. Read in camera data................
# change the following based on your own path:
DataFull <- read_csv("C:\\Users\\celin\\OneDrive - UW\\kaelis's files - Tinian Forest Bird project\\Cat Occupancy Study\\Data\\CatOccupancy_ImageData.csv")
  
# format date and time in data full
DataFull$DateTime <- ymd_hms(DataFull$DateTime)

# fix sites w/ incorrect year
DataFull <- DataFull |>
  mutate(
    DateTime = case_when(
      Note0 == "Year is wrong" ~ `year<-`(DateTime, 2024),
      TRUE ~ DateTime
    )
  )

# 1B. Read in deployment data.......
# change the following based on your own path:
DeploymentData <- 
  read_xlsx("C:\\Users\\celin\\OneDrive - UW\\kaelis's files - Tinian Forest Bird project\\Cat Occupancy Study\\Data\\Camera Depolyment and Termination.xlsx")

# rename site column
DeploymentData <- DeploymentData %>% 
  dplyr::rename(`Site` = `Site name`)

# 1C. Join data full and deployment info........ 
DataFull <- DataFull %>%
  left_join(DeploymentData %>% select(`Site`, `Deployment`, `Termination_1`,`Redeployment`,`Termination_2`),
            by = "Site")

# 1D. Assessing images taken during final two weeks for J4,J6 and G41
# they failed prematurely and were redeployed 
DataFull <- DataFull %>%
  mutate(
    DateTime = ymd_hms(DateTime),          # or ymd(), mdy(), etc.
    Termination_1 = ymd(Termination_1)
  )

DataFull <- DataFull %>%
  mutate(
    TwoWeeksPreTerm1 = case_when(
      Site %in% c("J4", "J6", "G41") &
        DateTime >= (Termination_1 - days(14)) &
        DateTime <= Termination_1 ~ TRUE,
      TRUE ~ FALSE
    )
  )

ProblemPeriodImages <- DataFull %>%
  filter(TwoWeeksPreTerm1)

#Filtering to redeployment window 
RedeployImages <- DataFull %>%
  filter(
    Site %in% c("J4", "J6", "G41"),
    DateTime >= Redeployment,
    DateTime <= Termination_2
  )

LastPhotoPreTerm1 <- DataFull %>%
  mutate(
    DateTime = ymd_hms(DateTime),
    Termination_1 = ymd(Termination_1)
  ) %>%
  filter(
    Site %in% c("J4", "J6", "G41"),
    DateTime < Termination_1
  ) %>%
  group_by(Site) %>%
  dplyr::summarise(
    Termination_1 = first(Termination_1),
    LastPhotoBeforeTerm1 = as.Date(max(DateTime, na.rm = TRUE)),
    DaysDifference = as.numeric(Termination_1 - LastPhotoBeforeTerm1)
  )

# Step 2: Format data for occupancy ################################
# 2A. Make occasion length 1 trap night.........
DataFull <- DataFull %>%
  mutate(Date = as.Date(DateTime))

# 2B. Define the species you'd like............
species <- "Cow"

# 2C. Define deployment intervals......
deployment_intervals <- bind_rows(
  DeploymentData |>
    transmute(
      Site,
      start = as.Date(Deployment),
      end = as.Date(Termination_1)
    ),
  
  DeploymentData |>
    transmute(
      Site,
      start = as.Date(Redeployment),
      end = as.Date(Termination_2)
    )
) |>
  filter(!is.na(start), !is.na(end))

deployment_intervals |>
  arrange(Site, start)

# 2D. Create camera history........
active_days <- deployment_intervals |>
  mutate(
    Date = map2(start, end, ~ seq(.x, .y, by = "day"))
  ) |>
  unnest(Date) |>
  select(Site, Date) |>
  distinct() |>
  mutate(active = TRUE)

# 2E. Detections per trap night................
DataFull <- DataFull %>%
  mutate(detected = case_when(DataFull$Animal_1 == species |
                                Animal_2 == species ~ 1,
                                .default = 0))

# Create have 1 or 0 detections per site per day (binary)............
daily_det <- DataFull %>%
  ungroup() %>%
  group_by(Site, Date) %>%
  dplyr::summarise(det = max(detected), .groups = "drop")


# 2F. Create daily detection history................
all_dates <- seq(
  min(deployment_intervals$start),
  max(deployment_intervals$end),
  by = "day"
)

daily_history <- tidyr::expand_grid(
  Site = DeploymentData$Site,
  Date = all_dates
) %>%
  left_join(active_days, by = c("Site", "Date")) %>%
  left_join(daily_det, by = c("Site", "Date")) %>%
  mutate(
    active = replace_na(active, FALSE),
    
    det = case_when(
      !active ~ NA_integer_,
      is.na(det) ~ 0L,
      TRUE ~ as.integer(det)
    )
  )

daily_wide <- daily_history %>%
  select(Site, Date, det) %>%
  pivot_wider(
    names_from = Date,
    values_from = det
  ) %>%
  arrange(match(Site, DeploymentData$Site))

y_daily <- as.matrix(daily_wide %>% select(-Site))

rownames(y_daily) <- daily_wide$Site

dim(y_daily)
table(as.vector(y_daily), useNA = "ifany")

# 2G. Build weekly detection history......
weekly_history <- daily_history %>%
  dplyr::mutate(
    Week = lubridate::floor_date(Date, unit = "week", week_start = 1)
  ) %>%
  dplyr::group_by(Site, Week) %>%
  dplyr::summarise(
    days_active = sum(active, na.rm = TRUE),
    detections = sum(det, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  dplyr::mutate(
    det = dplyr::case_when(
      days_active == 0 ~ NA_integer_,
      detections > 0 ~ 1L,
      TRUE ~ 0L
    )
  )

weekly_wide <- weekly_history %>%
  select(Site, Week, det) %>%
  pivot_wider(
    names_from = Week,
    values_from = det
  ) %>%
  arrange(match(Site, DeploymentData$Site))

y_weekly <- as.matrix(weekly_wide %>% select(-Site))

rownames(y_weekly) <- weekly_wide$Site

# 2H. Build unmarked dataframes........
umf_daily <- unmarkedFrameOccu(
  y = y_daily)

umf_weekly <- unmarkedFrameOccu(
  y = y_weekly)

# Step 3: Format covariate data ########################################
# 3A. Read in trap coordinates........
traps <- read_xls("C:\\Users\\celin\\OneDrive - UW\\kaelis's files - Tinian Forest Bird project\\Cat Occupancy Study\\Data\\cat_cam_deployment_landcover_type.xls")
glimpse(traps)

camera_sites <- traps %>%
  dplyr::rename(
    Site = Label,
    habitat = `CLASS/landcover`
  ) %>%
  mutate(
    Site = as.character(Site),
    habitat = NULL # the habitat data is not from Abimon 2019
  )

# Check that each site occurs once
nrow(camera_sites)
n_distinct(camera_sites$Site)

camera_pts <- st_as_sf(
  camera_sites,
  coords = c("Longitude", "Latitude"),
  crs = 4326
)

camera_pts <- st_transform(camera_pts, 32655)

st_crs(camera_pts)

# 3B. Read in covariate layers.........
#habitat
habitat <- st_read(
  "C:/Users/celin/OneDrive/Desktop/Tinian_GIS_layers/CNMI Hi-Res veg data/amidon_2016_tinian.shp")

st_crs(camera_pts) == st_crs(habitat)

#shoreline
shoreline <- st_read(
  "C:\\Users\\celin\\OneDrive\\Desktop\\Tinian_GIS_layers\\Tinian_shoreline\\Tinian_Shoreline.shp"
)

st_crs(camera_pts) == st_crs(shoreline)

shoreline <- st_geometry(shoreline)

#roads
roads <- st_read(
  "C:/Users/celin/OneDrive/Desktop/Tinian_GIS_layers/Tinian_roads/Roads Tinian.shp")

glimpse(roads)

# Make sure roads are in the same projected CRS as camera locations
roads <- st_transform(roads, st_crs(camera_pts))
st_crs(camera_pts) == st_crs(roads)

# Calculate road length in meters
roads <- roads %>%
  mutate(
    road_length_m = as.numeric(st_length(geometry))
  )

# Examine longest road features
roads %>%
  st_drop_geometry() %>%
  arrange(desc(road_length_m)) %>%
  select(featureNam, streetName, flag, isPaved, road_length_m) %>%
  head(395)

# Examine filtering by different road features
roads_500 <- roads %>%
  filter(road_length_m >= 500)

plot(st_geometry(roads_500))

roads_1000 <- roads %>%
  filter(road_length_m >= 1000)

plot(st_geometry(roads_1000))

roads_750 <- roads %>%
  filter(road_length_m >= 750)

plot(st_geometry(roads_750))

roads_paved <- roads |> 
  filter(isPaved == "yes")

plot(st_geometry(roads_paved)) # going to stick with paved roads for now

# filter by paved roads 
roads <- st_geometry(roads_paved)
plot(roads)

#MLA
MLA_activity <- st_read(
  "C:/Users/celin/OneDrive/Desktop/Tinian_GIS_layers/MLA_activity_areas/MLA_activity areas.shp")
st_crs(MLA_activity) == st_crs(camera_pts)

MLA_activity <- st_geometry(MLA_activity)

#elevation
elev <- rast("C:/Users/celin/OneDrive/Desktop/Tinian_GIS_layers/tinian_dem")
st_crs(elev) == st_crs(camera_pts) # bad
st_crs(elev) #makes sure to add EPSG
crs(elev) <- "EPSG:32655"
st_crs(elev) == st_crs(camera_pts) # good

#slope
slope <- terrain(
  elev,
  v = "slope",
  unit = "degrees",
  neighbors = 8
) #THIS WILL BE SLOW

#leaseback areas
leaseback <- st_read(
  "C:/Users/celin/OneDrive/Desktop/Tinian_GIS_layers/Leasebacks/LeasebackAreas.shp"
  )

st_crs(leaseback) == st_crs(camera_pts) 
leaseback <- st_transform(leaseback, st_crs(camera_pts))
st_crs(leaseback) == st_crs(camera_pts) 

leaseback <- st_geometry(leaseback)


# wetland areas
wetland <- st_read(
  "C:/Users/celin/OneDrive/Desktop/Tinian_GIS_layers/Wetlands/Wetlands.shp"
)
st_crs(wetland) == st_crs(camera_pts) 
wetland <- st_transform(wetland, st_crs(camera_pts))
st_crs(wetland) == st_crs(camera_pts)

plot(wetland) # need to filter to just Tinian

wetland <- st_geometry(wetland)

wetland_tinian <- st_intersection(
  wetland,
  st_union(shoreline)
)

plot(wetland_tinian)

wetland <- wetland_tinian

# 3C. Extract covariates at cameras........
# Extract elevation and slope at camera locations
camera_vect <- terra::vect(camera_pts)

elev_values <- terra::extract(elev, camera_vect)
slope_values <- terra::extract(slope, camera_vect)

site_covs <- camera_sites %>%
  dplyr::select(Site) %>%
  mutate(
    elevation = elev_values[[2]],
    slope = slope_values[[2]]
  )

site_covs

# Extract Abimon 2019 habitat data
camera_habitat <- st_join(
  camera_pts,
  habitat %>% dplyr::select(VegClass),
  join = st_intersects,
  left = TRUE
)
amidon_habitat <- camera_habitat %>%
  st_drop_geometry() %>%
  dplyr::select(Site, VegClass)
site_covs <- site_covs %>%
  left_join(amidon_habitat, by = "Site") %>%
  rename(habitat = VegClass)

# 3D.Calculate distance covariates
#shoreline
shoreline_boundary <- st_boundary(st_union(shoreline))
shore_dist <- st_distance(
  camera_pts,
  shoreline_boundary)
site_covs$d_to_shore <- as.numeric(shore_dist)

#roads
roads_union <- st_union(roads)
road_dist <- st_distance(
  camera_pts,
  roads_union)
site_covs$d_to_road <- as.numeric(road_dist)

#MLA
MLA_union <- st_union(MLA_activity)
MLA_dist <- st_distance(
  camera_pts,
  MLA_union)
site_covs$d_to_MLA <- as.numeric(MLA_dist)

# Identify cameras located inside an MLA area
site_covs$inside_MLA <- lengths(
  st_intersects(camera_pts, MLA_union)
) > 0

#leasebacks
leaseback_union <- st_union(leaseback)
leaseback_dist <- st_distance(
  camera_pts,
  leaseback_union)
site_covs$d_to_leaseback <- as.numeric(leaseback_dist)

#wetlands
wetland_union <- st_union(wetland)
wetland_dist <- st_distance(
  camera_pts,
  wetland_union)
site_covs$d_to_wetland <- as.numeric(wetland_dist)

# check output table
site_covs

# 3E. Realign sites with detection matrix.....
site_covs <- site_covs %>%
  slice(match(rownames(y_weekly), Site))

# 3F. Check correlation......
continuous_covs <- site_covs %>%
  dplyr::select(
    d_to_shore,
    d_to_road,
    d_to_MLA,
    d_to_leaseback,
    d_to_wetland,
    elevation,
    slope
  )

cor_matrix <- cor(
  continuous_covs,
  use = "pairwise.complete.obs",
  method = "pearson"
)

round(cor_matrix, 2)

# 3G. Standardize distance covariates......
site_covs <- site_covs %>%
  mutate(
    d_to_shore_z = as.numeric(scale(d_to_shore)),
    d_to_road_z = as.numeric(scale(d_to_road)),
    d_to_MLA_z = as.numeric(scale(d_to_MLA)),
    d_to_leaseback_z = as.numeric(scale(d_to_leaseback)),
    d_to_wetland_z = as.numeric(scale(d_to_wetland)),
    elevation_z = as.numeric(scale(elevation)),
    slope_z = as.numeric(scale(slope))
  )

# 3H. Add to unmarked dataframes.....
umf_daily <- unmarkedFrameOccu(
  y = y_daily,
  siteCovs = site_covs)
umf_weekly <- unmarkedFrameOccu(
  y = y_weekly,
  siteCovs = site_covs)

# Step 4: Occupancy models ############################
# 4A. Null occupancy models............... 
m0_daily <- occu(
  ~1 ~1,
  data = umf_daily)

m0_weekly <- occu(
  ~1 ~1,
  data = umf_weekly)

summary(m0_daily) # AIC of 659.9342 
summary(m0_weekly)

# Daily estimates
psi_daily <- backTransform(m0_daily, type = "state")
p_daily <- backTransform(m0_daily, type = "det")

# Weekly estimates
psi_weekly <- backTransform(m0_weekly, type = "state")
p_weekly <- backTransform(m0_weekly, type = "det")

# Display estimates
psi_daily
p_daily

psi_weekly
p_weekly

# Log-likelihood
logLik(m0_daily)
logLik(m0_weekly)

# Sticking with daily for now........

# 4B. Occupancy covariate models............
site_covs #covariates available

# habitat
m_psi_habitat <- occu(~1 ~ habitat, data = umf_daily)
summary(m_psi_habitat) # large SEs 

# elevation 
m_psi_elevation <- occu(~1 ~ elevation_z, data = umf_daily)
summary(m_psi_elevation) 

# slope 
m_psi_slope <- occu(~1 ~ slope_z, data = umf_daily)
summary(m_psi_slope) 

# distance to shore
m_psi_shore <- occu(~1 ~ d_to_shore_z, data = umf_daily)
summary(m_psi_shore) 

# distance to road 
m_psi_road <- occu(~1 ~ d_to_road_z, data = umf_daily)
summary(m_psi_road) 

# distance to MLA area
m_psi_MLA <- occu(~1 ~ d_to_MLA_z, data = umf_daily)
summary(m_psi_MLA) 

# inside or outside of MLA area
m_psi_inside_MLA <- occu(~1 ~ inside_MLA, data = umf_daily)
summary(m_psi_inside_MLA) 

# leasebacks 
m_psi_leaseback <- occu(~1 ~ d_to_leaseback_z, data = umf_daily)
summary(m_psi_leaseback) 

# wetlands 
m_psi_wetland <- occu(~1 ~ d_to_wetland_z, data = umf_daily)
summary(m_psi_wetland) 

# 4C. Detection covariate models.....
site_covs #covariates available

# habitat
m_p_habitat <- occu(~ habitat ~1, data = umf_daily)
summary(m_p_habitat) # large SEs

# elevation 
m_p_elevation <- occu(~ elevation_z ~1, data = umf_daily)
summary(m_p_elevation) 

# slope 
m_p_slope <- occu(~ slope_z ~1, data = umf_daily)
summary(m_p_slope) 

# distance to shore
m_p_shore <- occu(~ d_to_shore_z ~1, data = umf_daily)
summary(m_p_shore) 

# distance to road 
m_p_road <- occu(~ d_to_road_z ~1, data = umf_daily)
summary(m_p_road) 

# distance to MLA area
m_p_MLA <- occu(~ d_to_MLA_z ~1, data = umf_daily)
summary(m_p_MLA)

# inside or outside of MLA area
m_p_inside_MLA <- occu(~ inside_MLA ~1, data = umf_daily)
summary(m_p_inside_MLA) 

# leasebacks 
m_p_leaseback <- occu(~ d_to_leaseback_z ~1, data = umf_daily)
summary(m_p_leaseback) 

# wetlands 
m_p_wetland <- occu(~ d_to_wetland_z ~1, data = umf_daily)
summary(m_p_wetland) 

# 4C. Compare AICs .......................
models <- fitList(
  m0_daily,
  m_psi_habitat,
  m_psi_elevation,
  m_psi_slope,
  m_psi_shore,
  m_psi_road,
  m_psi_MLA,
  m_psi_inside_MLA,
  m_psi_leaseback,
  m_psi_wetland,
  m_p_habitat,
  m_p_elevation,
  m_p_slope,
  m_p_shore,
  m_p_road,
  m_p_MLA,
  m_p_inside_MLA,
  m_p_leaseback,
  m_p_wetland
)

# Generate the model selection table
modSel(models)

# combined detection model for roads and wetlands
cor(
  site_covs$d_to_road_z,
  site_covs$d_to_wetland_z,
  use = "complete.obs"
)

m_p_road_wetland <- occu(
  ~ d_to_road_z + d_to_wetland_z ~ 1,
  data = umf_daily
)

summary(m_p_road_wetland) # significantly lower AIC


# Step 5: Create plots #########################################
# top model 
m_p_road_wetland


# Prediction range for road distance
road_grid <- data.frame(
  d_to_road_z = seq(
    min(site_covs$d_to_road_z, na.rm = TRUE),
    max(site_covs$d_to_road_z, na.rm = TRUE),
    length.out = 100
  ),
  d_to_wetland_z = 0
)

# Prediction range for wetland distance
wetland_grid <- data.frame(
  d_to_road_z = 0,
  d_to_wetland_z = seq(
    min(site_covs$d_to_wetland_z, na.rm = TRUE),
    max(site_covs$d_to_wetland_z, na.rm = TRUE),
    length.out = 100
  )
)

# Predict detection probability
road_pred <- predict(
  m_p_road_wetland,
  type = "det",
  newdata = road_grid
) %>%
  bind_cols(road_grid)

wetland_pred <- predict(
  m_p_road_wetland,
  type = "det",
  newdata = wetland_grid
) %>%
  bind_cols(wetland_grid)


# Graph 1a: Detection probability vs. distance to roads.......
road_pred <- road_pred %>%
  mutate(
    distance_m = d_to_road_z * 527.8159 + 499.7396
  )

ggplot(road_pred, aes(
  x = distance_m,
  y = Predicted
)) +
  geom_ribbon(
    aes(ymin = lower, ymax = upper),
    alpha = 0.2
  ) +
  geom_line(linewidth = 1.2) +
  labs(
    title = "Cow Detection Probability vs. Distance to Roads",
    subtitle = "Wetland distance held at its mean",
    x = "Distance to Nearest Road (m)",
    y = "Predicted Detection Probability"
  ) +
  scale_y_continuous(limits = c(0, 1)) +
  theme_classic(base_size = 13) 

# Graph 1b: Detection probability vs. distance to wetlands
wetland_pred <- wetland_pred %>%
  mutate(
    distance_m = d_to_wetland_z * 1048.657 + 1816.618
  )

ggplot(wetland_pred, aes(
  x = distance_m,
  y = Predicted
)) +
  geom_ribbon(
    aes(ymin = lower, ymax = upper),
    alpha = 0.2
  ) +
  geom_line(linewidth = 1.2) +
  labs(
    title = "Cow Detection Probability vs. Distance to Wetlands",
    subtitle = "Road distance held at its mean",
    x = "Distance to Nearest Wetland (m)",
    y = "Predicted Detection Probability"
  ) +
  scale_y_continuous(limits = c(0, 1)) +
  theme_classic(base_size = 13)

# Graph 2: map of cattle detections
# Determine whether cattle were detected at each site
camera_detection <- data.frame(
  Site = rownames(y_daily),
  cattle_detected = ifelse(
    rowSums(y_daily, na.rm = TRUE) > 0,
    "Detected",
    "Not detected"
  )
)

# Join detection status to camera locations
camera_map <- camera_pts %>%
  left_join(camera_detection, by = "Site")

# Plot
map_observed <- ggplot() +
  geom_sf(
    data = shoreline,
    fill = "grey95",
    color = "grey40",
    linewidth = 0.3
  ) +
  geom_sf(
    data = camera_map,
    aes(color = cattle_detected),
    size = 3
  ) +
  scale_color_manual(
    values = c(
      "Detected" = "forestgreen",
      "Not detected" = "firebrick"
    )
  ) +
  labs(
    title = "Observed Cattle Detections at Camera Sites",
    color = "Cattle detection"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold"),
    legend.position = "bottom"
  )

map_observed



# Graph 3: distribution of cameras by distance from road and wetlands
distance_data <- site_covs %>%
  select(Site, d_to_road, d_to_wetland) %>%
  pivot_longer(
    cols = c(d_to_road, d_to_wetland),
    names_to = "feature",
    values_to = "distance_m"
  ) %>%
  mutate(
    feature = recode(
      feature,
      d_to_road = "Distance to Roads",
      d_to_wetland = "Distance to Wetlands"
    )
  )

ggplot(distance_data, aes(x = distance_m)) +
  geom_histogram(
    bins = 15,
    fill = "steelblue",
    color = "white"
  ) +
  facet_wrap(~feature, scales = "free_x") +
  labs(
    title = "Distribution of Camera Sites by Landscape Feature",
    x = "Distance (m)",
    y = "Number of Cameras"
  ) +
  theme_classic(base_size = 13)

# Graph 4: cattle detections by hour of the day
cattle_data <- DataFull %>%
  filter(
    Animal_1 == "Cow" | Animal_2 == "Cow"
  ) %>%
  mutate(
    DateTime = ymd_hms(DateTime, tz = "UTC")
  ) %>%
  arrange(Site, DateTime)

cattle_data <- cattle_data %>%
  mutate(
    DateTime = with_tz(DateTime, tzone = "Pacific/Saipan")
  )

cattle_events <- cattle_data %>%
  group_by(Site) %>%
  arrange(DateTime, .by_group = TRUE) %>%
  mutate(
    time_difference = as.numeric(
      difftime(DateTime, lag(DateTime), units = "mins")
    ),
    new_event = is.na(time_difference) |
      time_difference > 30,
    event_id = cumsum(new_event)
  ) %>%
  group_by(Site, event_id) %>%
  summarise(
    event_datetime = min(DateTime),
    .groups = "drop"
  ) %>%
  mutate(
    hour = hour(event_datetime)
  )

cattle_hourly_events <- cattle_events %>%
  count(hour, name = "independent_events") %>%
  complete(
    hour = 0:23,
    fill = list(independent_events = 0)
  )

ggplot(cattle_hourly_events, aes(
  x = hour,
  y = independent_events
)) +
  geom_col(
    fill = "darkseagreen",
    color = "black",
    width = 0.8
  ) +
  scale_x_continuous(
    breaks = 0:23
  ) +
  labs(
    title = "Independent Cattle Detection Events by Hour",
    subtitle = "Events separated by at least 30 minutes per camera",
    x = "Hour of Day (Tinian local time)",
    y = "Number of Independent Detection Events"
  ) +
  theme_classic(base_size = 13)

thresholds <- c(15, 30, 60)

event_comparison <- lapply(thresholds, function(threshold) {
  
  cattle_data %>%
    group_by(Site) %>%
    arrange(DateTime, .by_group = TRUE) %>%
    mutate(
      time_difference = as.numeric(
        difftime(DateTime, lag(DateTime), units = "mins")
      ),
      new_event = is.na(time_difference) |
        time_difference > threshold,
      event_id = cumsum(new_event)
    ) %>%
    group_by(Site, event_id) %>%
    summarise(
      event_datetime = min(DateTime),
      .groups = "drop"
    ) %>%
    mutate(
      hour = hour(event_datetime),
      threshold = paste(threshold, "minutes")
    ) %>%
    count(threshold, hour, name = "events")
}) %>%
  bind_rows()

ggplot(event_comparison, aes(
  x = hour,
  y = events,
  color = threshold
)) +
  geom_line(linewidth = 1) +
  geom_point(size = 2) +
  scale_x_continuous(breaks = seq(0, 23, by = 2)) +
  labs(
    title = "Cattle Detection Timing Across Independence Thresholds",
    x = "Hour of Day",
    y = "Independent Detection Events",
    color = "Independence threshold"
  ) +
  theme_classic(base_size = 13)

# Graph 4: number of days until cows are detected on all cameras
# Convert daily detection history to long format
daily_long <- as.data.frame(y_daily) %>%
  mutate(Site = rownames(y_daily)) %>%
  pivot_longer(
    cols = -Site,
    names_to = "date",
    values_to = "detection"
  ) %>%
  mutate(date = as.Date(date))

# Make sure deployment dates are Date objects
deployment_intervals <- deployment_intervals %>%
  mutate(
    start_date = as.Date(start),
    end_date = as.Date(end)
  )

# Find first detection within each deployment period
first_detection_by_deployment <- daily_long %>%
  inner_join(deployment_intervals, by = "Site") %>%
  filter(
    date >= start_date,
    date <= end_date,
    detection == 1
  ) %>%
  group_by(Site, start_date, end_date) %>%
  summarise(
    first_detection_date = min(date),
    .groups = "drop"
  )

# Add deployment periods with no detections
deployment_detection_summary <- deployment_intervals %>%
  left_join(
    first_detection_by_deployment,
    by = c("Site", "start_date", "end_date")
  ) %>%
  mutate(
    days_to_detection = as.integer(
      first_detection_date - start_date
    ) + 1
  ) %>%
  arrange(Site, start_date)

deployment_detection_summary


deployment_detection_summary %>%
  summarise(
    total_deployments = n(),
    deployments_with_detection = sum(
      !is.na(days_to_detection)
    ),
    deployments_without_detection = sum(
      is.na(days_to_detection)
    ),
    median_days = median(
      days_to_detection,
      na.rm = TRUE
    ),
    mean_days = mean(
      days_to_detection,
      na.rm = TRUE
    ),
    minimum_days = min(
      days_to_detection,
      na.rm = TRUE
    ),
    maximum_days = max(
      days_to_detection,
      na.rm = TRUE
    )
  )

ggplot(
  deployment_detection_summary %>%
    filter(!is.na(days_to_detection)) %>%
    arrange(days_to_detection) %>%
    mutate(camera_number = row_number()),
  aes(
    x = camera_number,
    y = days_to_detection
  )
) +
  geom_point(
    size = 3,
    color = "darkseagreen4"
  ) +
  scale_x_continuous(
    breaks = 1:50
  ) +
  labs(
    title = "Days to First Cattle Detection by Camera",
    x = "Camera Number",
    y = "Days from Deployment to First Detection"
  ) +
  theme_classic(base_size = 13)

# Archived graphs ########################################
# Graph X: Predicted probability of detection 
# Create prediction data using the camera-site covariates
camera_detection_pred <- site_covs %>%
  mutate(
    d_to_road_z = d_to_road_z,
    d_to_wetland_z = d_to_wetland_z
  )

# Predict detection probability
predictions <- predict(
  m_p_road_wetland,
  type = "det",
  newdata = camera_detection_pred
)

# Combine predictions with camera-site information
camera_detection_pred <- camera_detection_pred %>%
  mutate(
    detection_probability = predictions$Predicted,
    lower_CI = predictions$lower,
    upper_CI = predictions$upper
  )

head(camera_detection_pred)

camera_detection_map <- camera_pts %>%
  left_join(
    camera_detection_pred %>%
      select(Site, detection_probability),
    by = "Site"
  )

sum(is.na(camera_detection_map$detection_probability))

map_detection_probability <- ggplot() +
  geom_sf(
    data = shoreline,
    fill = "grey95",
    color = "grey40",
    linewidth = 0.3
  ) +
  geom_sf(
    data = camera_detection_map,
    aes(color = detection_probability),
    size = 3.5
  ) +
  scale_color_viridis_c(
    option = "viridis",
    limits = c(0, 1),
    name = "Predicted\ndetection probability"
  ) +
  labs(
    title = "Predicted Cattle Detection Probability",
    subtitle = "Camera-site predictions from the road and wetland model"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold"),
    legend.position = "right"
  )

map_detection_probability