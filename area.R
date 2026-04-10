library(sf)
library(rnaturalearth)
library(rnaturalearthdata)

# 1. Get African country polygons
africa <- ne_countries(continent = "Africa", returnclass = "sf")

# 2. Project to a suitable CRS for area calculation (equal-area)
# EPSG:102022 = Africa Albers Equal Area Conic
africa_proj <- st_transform(africa, 6933)

# 3. Compute area in square kilometers
africa_areas <- africa_proj %>%
  mutate(area_km2 = as.numeric(st_area(geometry)) / 1e6) %>%
  st_drop_geometry() %>%
  select(name_long, iso_a3, area_km2) %>%
  arrange(desc(area_km2))


country <- data.frame(country = unique(data_final$country))

africa_areas <- africa_areas %>%
  mutate(name_long =
           case_when(
             name_long == "Côte d'Ivoire" ~ "Ivory Coast",
             name_long == "Republic of the Congo" ~ "Republic of Congo",
             name_long == "Democratic Republic of the Congo" ~ "Democratic Republic of Congo",
             name_long == "The Gambia" ~ "Gambia",
             name_long == "Kingdom of eSwatini" ~ "eSwatini",
             TRUE  ~ name_long
             ))

country_area <- left_join(country, africa_areas, by = c("country" = "name_long"))
country_area <- country_area %>%
  mutate(log_area = log(area_km2))

data_final <- left_join(data_final, country_area, by = "country") %>%
  drop_na() 



