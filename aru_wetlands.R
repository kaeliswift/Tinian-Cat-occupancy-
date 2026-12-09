
aru_sites <- read_csv("2025 Fall Noise Study (Deployments).csv")

aru_pts <- st_as_sf(
  aru_sites,
  coords = c("Long", "Lat"),
  crs = 4326
)

aru_pts <- st_transform(aru_pts, 32655)

wetland_dist_aru <- st_distance(
  aru_pts,
  wetland_union)

aru_sites$d_to_wetland <- as.numeric(wetland_dist_aru)

aru_wetlands <- aru_sites |> 
  select(`Station Name`, d_to_wetland)

write.csv(aru_wetlands, "aru_wetland_distances.csv")
