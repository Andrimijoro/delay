
# Load libraries
library(sf)
library(rnaturalearth)
library(rnaturalearthdata)
library(dplyr)
library(terra)
library(geosphere)

location_data <- data_delay %>%
  select(country, longitude, latitude) %>%
  distinct(longitude, latitude, country)

pop <- rast("data_file/AFR_PPP_2020_adj_v2.tif")
points_sf = sf::st_as_sf(location_data, coords = c("longitude", "latitude"), crs = 4326)

###############
#from: https://stackoverflow.com/questions/9186496/determining-utm-zone-to-convert-from-longitude-latitude

find_one_utm_zone <- function(longitude, latitude) {
  
  # Special zones for Svalbard
  if (latitude >= 72.0 && latitude <= 84.0 ) {
    if (longitude >= 0.0  && longitude <  9.0)
      return("31X");
    if (longitude >= 9.0  && longitude < 21.0)
      return("33X")
    if (longitude >= 21.0 && longitude < 33.0)
      return("35X")
    if (longitude >= 33.0 && longitude < 42.0)
      return("37X")
  }
  # Special zones for Norway
  if (latitude >= 56.0 && latitude < 64.0 ) {
    if (longitude >= 0.0  && longitude <  3.0)
      return("31V");
    if (longitude >= 3.0  && longitude < 12.0)
      return("32V")
  }
  
  # North + South Poles
  
  if (latitude > 84.0){
    if ((longitude+180)%%360-180 < 0) {return("Y")}
    if ((longitude+180)%%360-180 > 0) {return("Z")}
  } else if (latitude < -80.0){
    if ((longitude+180)%%360-180 < 0) {return("A")}
    if ((longitude+180)%%360-180 > 0) {return("B")}
  }
  
  # Everything in the middle
  
  if ( (latitude>-80.0) && (latitude<=84.0) ){
    
    mid_zones <- LETTERS[c(3:8,10:14,16:24)] # C to X, skip I and O
    utm_letter <- mid_zones[ min(floor( (latitude + 80) / 8 )+1 , 20) ]
    utm_number <- (floor( (longitude + 180) / 6 ) %% 60) + 1 # modulo in case longitude is 0 to 360 instead of -180 to 180
    utm_zone <- paste0(utm_number, utm_letter)
    return(utm_zone)
    
  } else {
    stop("lat long not valid (or something else broke)")
  }
}

find_utm_zone <- function(lon, lat){
  purrr::map2_chr(.x = lon, .y = lat, .f = find_one_utm_zone)
}

#simple conversion from UTM zone to EPSG code
utm_to_epsg <- function(utm_zone) {
  # Extract zone number and latitude band letter
  zone_number <- as.numeric(sub("[A-Z]$", "", utm_zone))
  band_letter <- toupper(sub("^[0-9]+", "", utm_zone))
  
  # Define which band letters are in the northern hemisphere (N to X)
  northern_bands <- LETTERS[which(LETTERS == "N"):which(LETTERS == "X")]
  
  # Determine EPSG code
  epsg <- if (band_letter %in% northern_bands) {
    32600 + zone_number
  } else {
    32700 + zone_number
  }
  return(epsg)
}


points_sf = points_sf %>%
  mutate(
    coords = st_coordinates(geometry),
    long = coords[, 1],
    lat  = coords[, 2],
    utm_zone = find_utm_zone(long, lat)
  )

points_sf$utm_epsg = sapply(points_sf$utm_zone, utm_to_epsg)



list_radia = list()

for(i in 1:nrow(points_sf)) {
  print(i)
  #points_sf[i, ] <- st_transform(points_sf[i, ], crs = points_sf$utm_crs[i])
  projected_coords = st_transform(points_sf[i, ], crs = points_sf$utm_epsg[i])
  circle_50km = st_buffer(projected_coords, dist = 50000)
  circle_50km = st_transform(circle_50km, crs = 4326)
  
  list_radia[[i]] = circle_50km
}

radius_sf = bind_rows(list_radia)


# ggplot(radius_sf) +
#   geom_sf(aes(color = long), size = 1.5) +
#   scale_color_viridis_c(option = "plasma") +  # nice color gradient
#   theme_minimal()

pop_per_polygon <- extract(pop, vect(radius_sf$geometry), fun = sum, na.rm = TRUE)

pop_per_polygon <- cbind(pop_per_polygon, longitude = radius_sf$long, latitude = radius_sf$lat)

pop_per_polygon <- pop_per_polygon %>%
  dplyr::select(longitude, latitude, AFR_PPP_2020_adj_v2) %>%
  rename(pop_50km_rad = AFR_PPP_2020_adj_v2)

####Distance from Capital 



location_sf <- location_data %>%
  mutate(
    utm_zone = find_utm_zone(longitude, latitude)
  )

location_sf$utm_epsg = sapply(location_sf$utm_zone, utm_to_epsg)


data_capital <- location_sf %>%
  left_join(country_reference, by = "country") %>%
  select(longitude, latitude, long_cap, lat_cap, utm_epsg)


data_capital$dist <- pmap_dbl(data_capital, function(longitude, latitude, long_cap, lat_cap, utm_epsg){
  p1 <- st_sfc(st_point(c(longitude, latitude)), crs = 4326) |> st_transform(utm_epsg)
  p2 <- st_sfc(st_point(c(long_cap, lat_cap)), crs = 4326) |> st_transform(utm_epsg)
  as.numeric(st_distance(p1, p2))
})

# 1. Distance from the border
africa <- ne_countries(continent = "Africa", returnclass = "sf")
borders <- st_boundary(africa)

data_capital <- data_capital %>%
  mutate(
    dist_bord = pmap_dbl(
      list(
        longitude = longitude,
        latitude = latitude,
        utm_epsg = utm_epsg
      ),
      function(longitude, latitude, utm_epsg){
        p1 <- st_sfc(st_point(c(longitude, latitude)), crs = 4326) |> st_transform(utm_epsg)
        p2 <- st_transform(borders, utm_epsg)
        # 5. Find the minimum distance for each point
        as.numeric(min(st_distance(p1, p2)))
      }
    )
  )



spatial_data <- pop_per_polygon %>%
  left_join(data_capital, by = c("longitude", "latitude"))

spatial_data <- spatial_data %>%
  mutate(dist = dist/1000, dist_bord = dist_bord/1000)


saveRDS(spatial_data, "spatial_data.rds")
