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
library(patchwork)
library(rphylopic)
library(colorBlindness)
library(rnaturalearth) 
library(rnaturalearthdata)
library(ggspatial)
library(ggforce)
library(terra)
library(tidyterra)
library(marmap)
library(cowplot)
library(grid)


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
glimpse(shoreline)
plot(shoreline)
shoreline <- st_geometry(shoreline[8,]) # REMOVES WEIRD HARBOR THINGS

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

plot(st_geometry(roads_500)) # too many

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

# TOP MODEL #################################

m_p_psi_leaseback <- occu(
  ~ d_to_leaseback_z ~ d_to_leaseback_z,
  data = umf_daily
)

summary(m_p_psi_leaseback) # significantly lower AIC

leaseback_models <- fitList(m_p_psi_leaseback, 
       m_p_leaseback,
       m_psi_leaseback,
       m0_daily)

modSel(leaseback_models)

# Step 5: Create plots #########################################
# Top model 
m_p_psi_leaseback

# Prediction range for distance to leaseback areas
leaseback_grid <- data.frame(
  d_to_leaseback_z = seq(
    min(site_covs$d_to_leaseback_z, na.rm = TRUE),
    max(site_covs$d_to_leaseback_z, na.rm = TRUE),
    length.out = 100
  )
)

# Predict occupancy probability
leaseback_psi_pred <- predict(
  m_p_psi_leaseback,
  type = "state",
  newdata = leaseback_grid
) %>%
  bind_cols(leaseback_grid)

# Predict detection probability
leaseback_det_pred <- predict(
  m_p_psi_leaseback,
  type = "det",
  newdata = leaseback_grid
) %>%
  bind_cols(leaseback_grid)

# Reverse standardization of covariate
MEAN_LEASEBACK <- mean(site_covs$d_to_leaseback, na.rm = TRUE)
SD_LEASEBACK <- sd(site_covs$d_to_leaseback, na.rm = TRUE)

leaseback_psi_pred <- leaseback_psi_pred %>%
  mutate(
    distance_m = d_to_leaseback_z * SD_LEASEBACK + MEAN_LEASEBACK
  )

leaseback_det_pred <- leaseback_det_pred %>%
  mutate(
    distance_m = d_to_leaseback_z * SD_LEASEBACK + MEAN_LEASEBACK
  )

# Graph 1: top model probability of x vs covariate #######
# graph occupancy ...........
plot_psi <- ggplot(leaseback_psi_pred, aes(
  x = distance_m,
  y = Predicted
)) +
  geom_ribbon(
    aes(ymin = lower, ymax = upper),
    alpha = 0.2,
    fill = "#fdcdac60"
  ) +
  geom_line(linewidth = 1.2, color = "#fdcdac") +
  labs(
    x = "Distance to leaseback area (m)",
    y = "Predicted occupancy probability"
  ) +
  scale_y_continuous(
    limits = c(0, 1),
    expand = c(0, 0)
  ) +
  scale_x_continuous(expand = c(0,0)) +
  theme_classic(base_size = 13) +
  theme(
    axis.line = element_line(color = "grey70", linewidth = 0.5),
    axis.ticks = element_line(color = "grey70", linewidth = 0.4),
    axis.text = element_text(color = "grey50"),
    axis.title = element_text(color = "grey30")
  )

plot_psi


# get cow image
get_uuid("Bos taurus")

cow <- get_phylopic(uuid = "dc5c561e-e030-444d-ba22-3d427b60e58a")

# graph detection ...........
plot_det <- ggplot(leaseback_det_pred, aes(
  x = distance_m,
  y = Predicted
)) +
  geom_ribbon(
    aes(ymin = lower, ymax = upper),
    alpha = 0.2,
    fill = "#fdcdac60"
  ) +
  geom_line(linewidth = 1.2, color = "#fdcdac") +
  labs(
    x = "Distance to leaseback area (m)",
    y = "Predicted detection probability"
  ) +
  scale_y_continuous(
    limits = c(0, 1),
    expand = c(0, 0)
  ) + 
  scale_x_continuous(expand = c(0,0)) +
  theme_classic(base_size = 13) +
  theme(
    axis.line = element_line(color = "grey70", linewidth = 0.5),
    axis.ticks = element_line(color = "grey70", linewidth = 0.4),
    axis.text = element_text(color = "grey50"),
    axis.title = element_text(color = "grey30")
  ) +
  add_phylopic(img = cow, x = 6000, y = 0.75, 
               height = 0.15, fill = "#fdcdac")


plot_det


# check colorblindness
cvdPlot(plot_det)

# Combine occupancy and detection plots with panel labels
graph1 <- plot_grid(
  plot_psi,
  plot_det,
  labels = c("A", "B"),
  label_size = 13,
  label_fontface = "bold",
  label_x = 0.01,
  label_y = 1,
  hjust = 0,
  vjust = 1,
  ncol = 2,
  align = "hv",
  axis = "tblr",
  greedy = FALSE
)

graph1

# Save plot
ggsave("Figures\\DetectionProbs3.pdf", width = 16, height = 8) 


# Old code ........... #############
# Graph 1a: Detection probability vs. distance to roads.......
#road_pred <- road_pred %>%
#  mutate(
#    distance_m = d_to_road_z * 527.8159 + 499.7396
#  )
#max(road_pred$distance_m) # round axis to 3000


#plot1 <- ggplot(road_pred, aes(
#  x = distance_m,
#  y = Predicted
#)) +
 # geom_ribbon(
 #   aes(ymin = lower, ymax = upper),
 #   alpha = 0.2,
  #  fill = "#fdcdac60"
 # ) +
  #geom_line(linewidth = 1.2, color = "#fdcdac") +
  #labs(
  #  x = "Distance to nearest road (m)",
  #  y = "Predicted detection probability"
  #) +
  #scale_x_continuous(limits = c(0, 3000),
   #                  breaks = seq(from = 0, to = 3000, by = 1000),
    #                 expand = c(0,0)) +
  #scale_y_continuous(limits = c(0, 1),
   #                  expand = c(0,0)) +
  #theme_classic(base_size = 13) +
  #theme(
   # axis.line = element_line(color = "grey70", linewidth = 0.5),
    #axis.ticks = element_line(color = "grey70", linewidth = 0.4),
    #axis.text = element_text(color = "grey50"),
    #axis.title = element_text(color = "grey30")
  #)
#plot1

# Wetland distance held at its mean

# Graph 1b: Detection probability vs. distance to wetlands
#wetland_pred <- wetland_pred %>%
 # mutate(
  #  distance_m = d_to_wetland_z * 1048.657 + 1816.618
 # )
#max(wetland_pred$distance_m) # round axis to 4500

# add cow to the plot.....
#get_uuid("Bos taurus")

#cow <- get_phylopic(uuid = "dc5c561e-e030-444d-ba22-3d427b60e58a")

#plot2 <- ggplot(wetland_pred, aes(
 # x = distance_m,
#  y = Predicted
#)) +
#  geom_ribbon(
 #   aes(ymin = lower, ymax = upper),
  #  alpha = 0.2,
  #  fill = "#cbd5e880"
#  ) +
 # geom_line(linewidth = 1.2, color = "#cbd5e8") +
#  labs(
#    x = "Distance to nearest wetland (m)",
#    y = NULL
#  ) +
#  scale_x_continuous(breaks = seq(from = 0, to = 4500, by = 1000),
 #                    expand = c(0,0)) +
  #scale_y_continuous(limits = c(0, 1),
   #                  expand = c(0,0)) +
#  theme_classic(base_size = 13) +
 # theme(
  #  axis.line = element_line(color = "grey70", linewidth = 0.5),
   # axis.ticks = element_line(color = "grey70", linewidth = 0.4),
    #axis.text = element_text(color = "grey50"),
    #axis.title = element_text(color = "grey30")
#  ) +
 # add_phylopic(img = cow, x = 3500, y = 0.8, 
  #               height = 0.25, fill = "grey70")
#plot2
#   Road distance held at its mean

#graph1 <- plot1 + plot2
#graph1



# Graph 2: Map of cattle detections ###################
# Count the number of days cattle were detected at each camera
camera_detection <- data.frame(
  Site = rownames(y_daily),
  n_detection_days = rowSums(y_daily, na.rm = TRUE)
) %>%
  mutate(
    cattle_detected = ifelse(
      n_detection_days > 0,
      "Detected",
      "Not detected"
    )
  )

# Join detection information to camera locations
camera_map <- camera_pts %>%
  left_join(camera_detection, by = "Site")

# get MLA boundary .....
MLA <- st_read(
  "C:\\Users\\celin\\OneDrive\\Desktop\\Tinian_GIS_layers\\MLA_boundary\\MLA_Boundary_2025.shp")
st_crs(camera_pts) == st_crs(MLA)

MLA <- st_transform(MLA, st_crs(camera_pts))
st_crs(camera_pts) == st_crs(MLA)

MLA <- st_geometry(MLA)
plot(MLA)

# make cow png .............
library(grImport2)
library(png)
library(ggimage)
#  "#B07BB8"

# Save the orange cow under a new filename
png(
  filename = "cow_icon_orange.png",
  width = 1000,
  height = 1000,
  bg = "transparent"
)

grid::grid.newpage()

grImport2::grid.picture(
  cow,
  gpFUN = function(gp) {
    grid::gpar(
      col = "#fdcdac",
      fill = "#fdcdac"
    )
  }
)

dev.off()

# extract camera coordinates
camera_coords <- camera_map %>%
  mutate(
    x = st_coordinates(.)[, 1],
    y = st_coordinates(.)[, 2]
  ) %>%
  st_drop_geometry()

# Orange gradient for detection frequency
orange_palette <- colorRampPalette(
  c("#fdcdac", "#fc8d62", "#d94801")
)(100)

# Assign a color to each camera based on detection days
camera_coords <- camera_coords %>%
  mutate(
    detection_color = orange_palette[
      pmax(
        1,
        pmin(
          100,
          ceiling(n_detection_days / max(n_detection_days) * 100)
        )
      )
    ]
  )

# create Tinian cow map.........
map <- ggplot() +
  
  # Tinian shoreline
  geom_sf(
    data = shoreline,
    color = NA,
    fill = "white"
  ) +
  
  # Cameras without cattle detections
  geom_sf(
    data = camera_map %>% filter(n_detection_days == 0),
    aes(color = cattle_detected),
    size = 2,
    shape = "x"
  ) +
  ggimage::geom_image(
    data = camera_coords %>% filter(n_detection_days > 0),
    aes(
      x = x,
      y = y,
      image = I("cow_icon_orange.png")
    ),
    color = camera_coords$detection_color[
      camera_coords$n_detection_days > 0
    ],
    size = 0.050
  ) +
  
  scale_size_continuous(
    range = c(0.025, 0.075),
    guide = "none"
  ) +
  
  scale_color_manual(
    values = c("Not detected" = "#B3B3B3"),
    guide = "none"
  ) +
  
  theme_minimal(base_size = 13) +
  labs(x = NULL, y = NULL) +
  theme(
    axis.title.x = element_blank(),
    axis.title.y = element_blank()
  ) +
  theme(
    panel.background = element_rect(
      fill = "#8DA0CB70",
      color = NA
    ),
    panel.grid = element_blank(),
    plot.background = element_rect(
      fill = "white",
      color = NA
    ),
    legend.position = "right"
  ) +
  
  scale_x_continuous(
    breaks = seq(145.58, 145.66, by = 0.04),
    labels = paste0(
      sprintf("%.2f", seq(145.58, 145.66, by = 0.04)), "°E"
    )
  ) +
  
  scale_y_continuous(
    breaks = seq(14.95, 15.10, by = 0.05),
    labels = paste0(
      sprintf("%.2f", seq(14.95, 15.10, by = 0.05)), "°N"
    )
  )

map

# number of days with cattle detections .........
min_days <- min(camera_coords$n_detection_days[camera_coords$n_detection_days > 0])
max_days <- max(camera_coords$n_detection_days, na.rm = TRUE)

mid_days <- round((min_days + max_days) / 2)

min_days
mid_days
max_days

# Function to save a cow silhouette in a specified color
save_cow <- function(filename, color) {
  png(filename, width = 1000, height = 1000, bg = "transparent")
  grid::grid.newpage()
  
  grImport2::grid.picture(
    cow,
    gpFUN = function(gp) {
      grid::gpar(col = color, fill = color)
    }
  )
  
  dev.off()
}

save_cow("cow_light.png", "#fdcdac")
save_cow("cow_mid.png", "#fc8d62")
save_cow("cow_dark.png", "#d94801")


# create custom legend..........
# create compact custom legend ..........
legend_cattle <- ggdraw() +
  
  draw_label(
    "Cameras",
    x = 0.05, y = 0.66,
    hjust = 0,
    fontface = "bold",
    size = 10,
    color = "grey30"
  ) +
  # Minimum
draw_image("cow_light.png",
           x = 0.05, y = 0.52,
           width = 0.12, height = 0.12) +
  draw_label(
    paste0("Detected for ", min_days, " day"),
    x = 0.23, y = 0.58,
    hjust = 0, size = 10
  ) +
  
  # Intermediate
  draw_image("cow_mid.png",
             x = 0.05, y = 0.48,
             width = 0.12, height = 0.12) +
  draw_label(
    paste0("Detected for ", mid_days, " days"),
    x = 0.23, y = 0.54,
    hjust = 0, size = 10
  ) +
  
  # Maximum
  draw_image("cow_dark.png",
             x = 0.05, y = 0.44,
             width = 0.12, height = 0.12) +
  draw_label(
    paste0("Detected for ", max_days, " days"),
    x = 0.23, y = 0.50,
    hjust = 0, size = 10
  ) +
  
  # No detections
  draw_grob(
    pointsGrob(
      x = 0.15, y = 0.46,
      pch = "x",
      size = unit(2.5, "mm"),
      gp = gpar(col = "#B3B3B3")
    )
  ) +
  draw_label(
    "Not detected",
    x = 0.23, y = 0.46,
    hjust = 0, size = 10
  )


# combine main map and legend ..........
map_final <- ggdraw() +
  draw_plot(
    map,
    x = 0,
    y = 0,
    width = 0.68,
    height = 1
  ) +
  draw_plot(
    legend_cattle,
    x = 0.6,
    y = 0,
    width = 0.32,
    height = 1
  )
map_final

# create bounding box for CNMI ........................
# change to the box for your own study area
# Bounding box around Tinian and nearby islands
tinian_bbox <- st_bbox(
  c(
    xmin = 144.5,
    xmax = 147.0,
    ymin = 13.5,
    ymax = 16.5
  ),
  crs = st_crs(4326)
)

# Extract world countries
world_sf <- ne_countries(
  scale = "medium",
  returnclass = "sf"
)

# Orthographic projection centered on Tinian
ortho_proj <- "+proj=ortho +lat_0=15 +lon_0=145.62"

# Transform world data and Tinian bounding box
world_ortho <- st_transform(world_sf, crs = ortho_proj)

box <- st_as_sfc(tinian_bbox)
box_ortho <- st_transform(box, crs = ortho_proj)

# create inset map
inset <- ggplot() +
  geom_circle(
    aes(x0 = 0, y0 = 0, r = 6.37e6),
    fill = "#8DA0CB70",
    color = NA,
    linewidth = 0.2
  ) +
  geom_sf(
    data = world_ortho,
    fill = "white",
    color = "white"
  ) +
  geom_sf(
    data = box_ortho,
    fill = NA,
    color = "#FC8D62",
    linewidth = 0.6
  ) +
  coord_sf(
    crs = ortho_proj,
    clip = "on"
  ) +
  theme_void() +
  theme(
    plot.background = element_rect(fill = NA, color = NA),
    panel.background = element_rect(fill = NA, color = NA)
  )

inset

# inset the map to main map
map_final +
  inset_element(
    inset,
    left = 0.75,
    bottom = 0.70,
    right = 0.95,
    top = 0.95,
    align_to = "full"
  )

# check colorblindness
cvdPlot(map_final)
cvdPlot(inset)

# Save plot
ggsave("Figures\\CattleMap3.pdf", width = 7, height = 5) 

# Old code ......... ###########
# make the non-cow map..........
#map <- ggplot() +

# Tinian elevation
# geom_sf(
#  data = shoreline,
# color = NA,
#  fill = "grey95"
# ) +

# Camera locations
#  geom_sf(
#    data = camera_map,
#    aes(color = cattle_detected),
#    size = 2,
#   shape = 19
#)  +
#scale_color_manual(
# values = c(
#  "Detected" = "#66C2A5",
# "Not detected" = "#B3B3B3"
#  ),
# name = "Cattle"
#  ) +

# MLA boundary
# geom_sf(
#  data = MLA,
#  fill = NA,
#  color = "grey70",
#  linewidth = 0.5
#) +

# theme_minimal(base_size = 13) +

#theme(
# Continuous blue ocean
# panel.background = element_rect(
#  fill = "#8DA0CB70",
#  color = NA
#),

# No grid lines
#panel.grid = element_blank(),

#plot.background = element_rect(
# fill = "white",
#color = NA
#  ),

# legend.position = "right"
#  ) +
# scale_x_continuous(
#  breaks = seq(145.58, 145.66, by = 0.04),
# labels = paste0(
#  sprintf("%.2f", seq(145.58, 145.66, by = 0.04)), " E"
#  )
#  ) +

# scale_y_continuous(
#  breaks = seq(14.95, 15.10, by = 0.05),
# labels = paste0(
#  sprintf("%.2f", seq(14.95, 15.10, by = 0.05)), " N"
#  )
#  )




# Graph 3: Distribution of cameras by distance from road and wetlands ##########
distance_data <- site_covs %>%
  select(Site, d_to_road, d_to_wetland, d_to_leaseback, d_to_shore) %>%
  pivot_longer(
    cols = c(d_to_road, d_to_wetland, d_to_leaseback, d_to_shore),
    names_to = "feature",
    values_to = "distance_m"
  ) %>%
  mutate(
    feature = recode(
      feature,
      d_to_road = "Distance to road",
      d_to_wetland = "Distance to wetland",
      d_to_leaseback = "Distance to leaseback area",
      d_to_shore = "Distance to shoreline"
    )
  )

distance_graph <- ggplot(distance_data, aes(x = distance_m, fill = feature)) +
  geom_histogram(
    bins = 15,
    color = "white"
  ) +
  facet_wrap(~feature, scales = "free_x") +
  scale_fill_manual(
    values = c(
      "Distance to leaseback area" = "#FDCDAC",
      "Distance to road" = "#F4CAE4",
      "Distance to wetland" = "#CBD5E8",
      "Distance to shoreline" = "#FFF2AE"),
    guide = "none"
  ) +
  scale_x_continuous(
    limits = c(0, 8000),
    breaks = seq(0, 8000, by = 2000),
    labels = c("", "2000", "4000", "6000", ""),
    expand = c(0,0)
  ) +
  scale_y_continuous(
    limits = c(0,15),
    breaks = seq(0, 15, by =5),
    expand = c(0,0)
  ) +
  labs(
    x = "Distance (m)",
    y = "Number of cameras"
  ) +
  theme_classic(base_size = 13) +
  theme(
    strip.background = element_blank(),
    strip.text = element_text(color = "grey30", face = "bold"),
    axis.line = element_line(color = "grey70", linewidth = 0.5),
    axis.ticks = element_line(color = "grey70", linewidth = 0.4),
    axis.text = element_text(color = "grey50"),
    axis.title = element_text(color = "grey30"),
    panel.spacing.x = unit(1, "cm"))
distance_graph


# histogram with cattle detections ###########
# Create detection status for each camera
camera_detection <- data.frame(
  Site = rownames(y_daily),
  cattle_detected = ifelse(
    rowSums(y_daily, na.rm = TRUE) > 0,
    "Detected",
    "Not detected"
  )
)

distance_data <- site_covs %>%
  select(Site, d_to_road, d_to_wetland, d_to_leaseback, d_to_shore) %>%
  pivot_longer(
    cols = c(d_to_road, d_to_wetland, d_to_leaseback, d_to_shore),
    names_to = "feature",
    values_to = "distance_m"
  ) %>%
  mutate(
    feature = recode(
      feature,
      d_to_road = "Distance to road",
      d_to_wetland = "Distance to wetland",
      d_to_leaseback = "Distance to leaseback area",
      d_to_shore = "Distance to shoreline"
    )
  ) %>%
  left_join(camera_detection, by = "Site") %>%
  mutate(
    fill_group = paste(feature, cattle_detected, sep = ": ")
  )

distance_data <- distance_data %>%
  mutate(
    cattle_detected = factor(
      cattle_detected,
      levels = c("Not detected", "Detected")
    )
  )

#install.packages("ggpattern")
library(ggpattern)

distance_graph <- ggplot(
  distance_data,
  aes(
    x = distance_m,
    fill = feature,
    pattern = cattle_detected
  )
) +
  geom_histogram_pattern(
    bins = 15,
    color = "white",
    pattern_colour = "white",
    pattern_fill = NA,
    pattern_density = 0.15,
    pattern_spacing = 0.03,
    pattern_angle = 45,
    pattern_key_scale_factor = 0.8
  ) +
  facet_wrap(~feature, scales = "free_x") +
  
  # Feature colors
  scale_fill_manual(
    values = c(
      "Distance to leaseback area" = "#FDCDAC",
      "Distance to road" = "#F4CAE4",
      "Distance to wetland" = "#CBD5E8",
      "Distance to shoreline" = "#FFF2AE"
    ),
    guide = "none"
  ) +
  
  # Detection status legend
  scale_pattern_manual(
    name = "Cattle detection",
    values = c(
      "Detected" = "stripe",
      "Not detected" = "none"
    ),
    labels = c(
      "Detected" = "Cattle detected",
      "Not detected" = "Cattle not detected"
    )  ) +
  guides(
    pattern = guide_legend(
      override.aes = list(
        fill = "#B3B3B3",
        colour = "white",
        pattern_fill = "white",
        pattern_colour = "white"
      )
    )
  ) +
  
  scale_x_continuous(
    limits = c(0, 8000),
    breaks = seq(0, 8000, by = 2000),
    labels = c("", "2000", "4000", "6000", ""),
    expand = c(0, 0)
  ) +
  scale_y_continuous(
    limits = c(0, 15),
    breaks = seq(0, 15, by = 5),
    expand = c(0, 0)
  ) +
  
  labs(
    x = "Distance (m)",
    y = "Number of cameras"
  ) +
  
  theme_classic(base_size = 13) +
  theme(
    strip.background = element_blank(),
    strip.text = element_text(color = "grey30", face = "bold"),
    axis.line = element_line(color = "grey70", linewidth = 0.5),
    axis.ticks = element_line(color = "grey70", linewidth = 0.4),
    axis.text = element_text(color = "grey50"),
    axis.title = element_text(color = "grey30"),
    panel.spacing.x = unit(1, "cm"),
    legend.position = "right",
    legend.title = element_blank()
  )

distance_graph

# Save graph
ggsave("Figures\\DistanceFrequency3.pdf", width = 16, height = 8) 

# map with distance covariates......... #############
cov_map <- ggplot() +
  
  # Tinian shoreline
  geom_sf(
    data = shoreline,
    fill = "white",
    color = "#FFF2AE"
  ) +
  # roads 
  geom_sf(
    data = roads,
    color = "#F4CAE4"
  ) + 
  # wetlands 
  geom_sf(
    data = wetland,
    color = "#CBD5E8",
    fill = "#CBD5E8"
  ) +
  # leasebacks
  geom_sf(
    data = leaseback,
    color = "#FDCDAC",
    fill = "#FDCDAC"
  ) +
  # Camera locations
  geom_sf(
    data = camera_map,
    color = "#B3B3B3",
    size = 2,
    shape = 19
  )  +
  
  theme_minimal(base_size = 13) +
  
  theme(
    # Continuous blue ocean
    panel.background = element_rect(
      fill = "#8DA0CB70",
      color = NA
    ),
    
    # No grid lines
    panel.grid = element_blank(),
    
    plot.background = element_rect(
      fill = "white",
      color = NA
    ),
    
    legend.position = "right"
  ) +
  scale_x_continuous(
    breaks = seq(145.58, 145.66, by = 0.04),
    labels = paste0(
      sprintf("%.2f", seq(145.58, 145.66, by = 0.04)), " E"
    )
  ) +
  
  scale_y_continuous(
    breaks = seq(14.95, 15.10, by = 0.05),
    labels = paste0(
      sprintf("%.2f", seq(14.95, 15.10, by = 0.05)), " N"
    )
  )
cov_map 

distance_graph + cov_map





# Graph 4: Frequency of cattle detections ########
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

plot4a <- ggplot(event_comparison, aes(
  x = hour,
  y = events,
  fill = threshold
)) +
  geom_area() +
  #geom_line(linewidth = 1) +
  #geom_point(size = 2) +
  scale_fill_manual(
    values = c(
      "15 minutes" = "#fdcdac",
      "30 minutes" = "#fc8d62",
      "60 minutes" = "#d94801"
    )
  )+
  scale_x_continuous(breaks = seq(0, 23, by = 2),
                     expand = c(0,0)) +
  scale_y_continuous(expand = c(0,0)) +
  labs(
    title = "Cattle detection frequency in a day",
    x = "Time of day (hours)",
    y = "Number of detection events",
    fill = "Independent detection threshold"
  ) +
  theme_classic(base_size = 13) +
  theme(
    axis.line = element_line(color = "grey70", linewidth = 0.5),
    axis.ticks = element_line(color = "grey70", linewidth = 0.4),
    axis.text = element_text(color = "grey50"),
    axis.title = element_text(color = "grey30"),
    legend.title = element_text(size = 9),
    legend.text = element_text(size = 7, color = "grey30"),
  ) 

plot4a

# check colorblindness
cvdPlot(plot4a)

# Graph 4b: number of days until cows are detected on all cameras ..............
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

plot4b <- ggplot(
  deployment_detection_summary %>%
    filter(!is.na(days_to_detection)) %>%
    arrange(days_to_detection) %>%
    mutate(camera_number = row_number()),
  aes(
    x = camera_number,
    y = days_to_detection
  )
) +
  geom_smooth(
    method = "loess",
    formula = y ~ x,
    se = TRUE,
    fullrange = TRUE,
    color = "#d94801",
    fill = "#fdcdac",
    linewidth = 0.5
  ) +
  geom_point(
    size = 2.5,
    color = "#fc8d62",
    alpha = 0.8
  ) +
  scale_x_continuous(
    breaks = seq(0, 50, by = 5),
    expand = expansion(mult = 0, add = 0)
  ) +
  scale_y_continuous(
    breaks = seq(0, 40, by = 5),
    expand = expansion(mult = 0, add = 0)
  ) +
  labs(
    title = "Days until first cattle detection",
    x = "Number of cameras",
    y = "Number of days"
  ) +
  coord_flip(
    xlim = c(0, 50),  
    ylim = c(0, 40),  
    expand = FALSE
  ) +
  theme_classic(base_size = 13) +
  theme(
    axis.line = element_line(color = "grey70", linewidth = 0.5),
    axis.ticks = element_line(color = "grey70", linewidth = 0.4),
    axis.text = element_text(color = "grey50"),
    axis.title = element_text(color = "grey30"),
  ) 

plot4b 

plot4b + plot4a 


# adding cattle image to plot4a
# trying to inset cattle image...
library(magick)

cow_jpg <- magick::image_read("RCNX5143.JPG")

image_panel <- ggdraw() +
  draw_image(
    cow_jpg,
    x = 0.1,
    y = 0.1,
    width = 0.8,
    height = 0.8
  )

# Extract legend
legend <- cowplot::get_legend(
  plot4a + theme(legend.position = "right")
)

plot4a_main <- plot4a +
  theme(
    legend.position = "none"
  )

image_panel <- ggdraw() +
  draw_image(
    cow_jpg,
    x = 0.05,
    y = 0,
    width = 0.85,
    height = 0.8
  )

right_side <- plot_grid(
  image_panel,
  legend,
  ncol = 1,
  rel_heights = c(0.7, 1)
)

plot4a_final <- plot_grid(
  plot4a_main,
  right_side,
  ncol = 2,
  rel_widths = c(1, 0.32)
)

plot4a_final <- plot_grid(
  plot4a_main,
  right_side,
  ncol = 2,
  rel_widths = c(1, 0.45)
)

combined_plot <- plot_grid(
  plot4b,
  plot4a_final,
  ncol = 2,
  labels = c("A", "B"),
  rel_widths = c(1, 1.45),
  align = "h"
)

combined_plot

#### removing titles and re-adding them
plot4b_clean <- plot4b +
  labs(title = NULL)

plot4a_main <- plot4a +
  labs(title = NULL) +
  theme(legend.position = "none")

image_panel <- ggdraw() +
  draw_image(
    cow_jpg,
    x = 0.1,
    y = -0.7,
    width = 0.9,
    height = 0.95
  )

right_side <- plot_grid(
  image_panel,
  legend,
  ncol = 1,
  rel_heights = c(0.9, 1.2)
)

plot4a_final <- plot_grid(
  plot4a_main,
  right_side,
  ncol = 2,
  rel_widths = c(1, 0.4)
)

# Figure A
panel_A <- ggdraw() +
  draw_plot(
    plot4b_clean,
    x = 0,
    y = 0,
    width = 1 / 1.4,
    height = 0.92
  ) +
  draw_label(
    "A",
    x = 0.01, y = 0.92,
    hjust = 0, vjust = 1,
    fontface = "bold", size = 13
  )

# Figure B
panel_B <- ggdraw() +
  draw_plot(
    plot4a_final,
    x = 0,
    y = 0,
    width = 1,
    height = 0.92
  ) +
  draw_label(
    "B",
    x = 0.01, y = 0.92,
    hjust = 0, vjust = 1,
    fontface = "bold", size = 13
  )

# reduce margins and combine plots...

panel_A <- panel_A +
  theme(plot.margin = margin(5, -1, 5, 5))

panel_B <- panel_B +
  theme(plot.margin = margin(5, 5, 5, 0))

combined_plot <- plot_grid(
  panel_A,
  panel_B,
  ncol = 2,
  rel_widths = c(0.9, 1),
  align = "hv",
  axis = "tb"
)

combined_plot <- ggdraw() +
  draw_plot(panel_A, x = 0, width = 0.52) +
  draw_plot(panel_B, x = 0.40, width = 0.52)

combined_plot


# Save graph 4....
ggsave("Figures\\DetectionFrequency3.pdf", width = 16, height = 8) 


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