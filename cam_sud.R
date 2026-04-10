###Africa map
# Load required libraries
library(ggplot2)
library(sf)
library(rnaturalearth)
library(rnaturalearthdata)
library(viridis)       # Better colormap for print
library(ggthemes)      # Optional for theme_clean
library(ggspatial) 

# Load Africa shapefile
africa <- ne_states(country = "Sudan", returnclass = "sf")

# Your conflict data: make sure it's a data.frame with 'longitude', 'latitude', and 'delay' columns
# Replace this with your actual data
# Example:
# events <- read.csv("your_data.csv")
data_cam <- data_final %>%
  filter(historical == "no", country == "Sudan")
# Convert your data to sf object
events_sf <- st_as_sf(data_cam, coords = c("longitude", "latitude"), crs = 4326)

plot_sudan <- ggplot() +
  geom_sf(data = africa, fill = "grey95", color = "grey60", size = 0.2) +
  geom_sf(data = events_sf, aes(color = delays), size = 0.7, alpha = 0.8) +
  scale_color_viridis(
    name = "Delay\n(weeks)",
    option = "plasma",
    direction = -1,
    limits = c(0, 20),
    oob = scales::squish,
    breaks = c(0, 5, 10, 15, 20),
    labels = c("0", "5", "10", "15", expression("\u2265"*20))
  ) +
  annotation_scale(location = "bl", pad_y = unit(0, "in"), width_hint = 0.3, style = "ticks") +
  # annotation_north_arrow(location = "bl", which_north = "true",
  #                        pad_x = unit(0.3, "in"), pad_y = unit(0.1, "in"),
  #                        style = north_arrow_fancy_orienteering) +
  theme_void(base_size = 11) +  # Removes grid and axis lines
  theme(
    legend.position = "right",
    plot.title = element_text(size = 18, face = "bold", hjust = 0.5)  ) +
  labs(
    x = NULL, y = NULL, title = "Sudan"
  )


print(plot_sudan)
ggsave("sudan.pdf",plot = plot_sudan, width = 7, height = 9, units = "in", dpi = 600)


##########################

# Load Africa shapefile
africa <- ne_states(country = "Cameroon", returnclass = "sf")

# Your conflict data: make sure it's a data.frame with 'longitude', 'latitude', and 'delay' columns
# Replace this with your actual data
# Example:
# events <- read.csv("your_data.csv")
data_cam <- data_final %>%
  filter(historical == "no", country == "Cameroon")
# Convert your data to sf object
events_sf <- st_as_sf(data_cam, coords = c("longitude", "latitude"), crs = 4326)

plot_cam <- ggplot() +
  geom_sf(data = africa, fill = "grey95", color = "grey60", size = 0.2) +
  geom_sf(data = events_sf, aes(color = delays), size = 0.7, alpha = 0.8) +
  scale_color_viridis(
    name = "Delay\n(weeks)",
    option = "plasma",
    direction = -1,
    limits = c(0, 20),
    oob = scales::squish,
    breaks = c(0, 5, 10, 15, 20),
    labels = c("0", "5", "10", "15", expression("\u2265"*20))
  ) +
  annotation_scale(location = "bl", width_hint = 0.3, style = "ticks") +
  annotation_north_arrow(location = "bl", which_north = "true",
                         pad_x = unit(0.4, "in"), pad_y = unit(3.8, "in"),
                         style = north_arrow_fancy_orienteering) +
  theme_void(base_size = 11) +  # Removes grid and axis lines
  theme(
    legend.position = "right",
    plot.title = element_text(size = 18, face = "bold", hjust = 0.5)
  ) +
  labs(
    x = NULL, y = NULL, title = "Cameroon"
  )


print(plot_cam)

ggsave("cameroon.pdf",plot = plot_cam, width = 7, height = 9, units = "in", dpi = 300)

cam_som <- (plot_cam + plot_sudan) +
  plot_layout(
  nrow = 1,
  ncol = 2,
  guides = "collect" # column 1 = 2x wider than column 2
) &
  theme(legend.position = "bottom")

print(cam_som)

ggsave("cam_sud.pdf",plot = cam_som, width = 11, height = 7, units = "in", dpi = 300)


# check <- data_final %>%
#   filter(historical == "no", country == "Sudan") %>%
#   mutate(delays = ifelse(delays >20, 20, delays)) %>%
#   group_by(delays) %>%
#   tally()
