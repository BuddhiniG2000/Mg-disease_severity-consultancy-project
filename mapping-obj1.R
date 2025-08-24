# loading data set 
data <- Project_2_site_wise_data_set

# load packages 
library(dplyr)

# Create mapping_data from site_summary
mapping_data <- data %>%
  select(
    Serial_No,
    AGRO_ECO_R,
    GPS_location,
    X,
    Y,
    total_galls,
    disease_severity,
    `Disease Incidence percent`
  )

head(mapping_data)


#..........................................................................................................................................
# mapping 
library(sf)
library(dplyr)
library(ggplot2)
library(viridis)

# REST URL for agro-ecological region polygons
aer_url <- "https://gisapps.nsdi.gov.lk/server/rest/services/Srilanka/Agriculture/MapServer/34/query?where=1%3D1&outFields=zone,agro_eco_r&outSR=4326&f=geojson"

# Read the polygons into R
aer <- st_read(aer_url)

sites_sf <- st_as_sf(mapping_data,
                     coords = c("X","Y"),
                     crs = 4326,
                     remove = FALSE)


ggplot() +
  geom_sf(data = aer, aes(fill = zone), color = "white", size = 0.3) +
  geom_sf(data = sites_sf, aes(size = `Disease Incidence percent`,
                               color = `Disease Incidence percent`),
          alpha = 0.8) +
  scale_fill_viridis_d(name = "AE Region", option = "C") +
  scale_color_viridis(name = "Incidence (%)", option = "C", direction = -1) +
  scale_size(range = c(2, 7), name = "Incidence (%)") +
  labs(title = "Mg Disease Incidence (%) by Agro-Ecological Region") +
  theme_minimal()


ggplot() +
  geom_sf(data = aer, aes(fill = zone), color = "white", size = 0.3) +
  geom_sf(data = sites_sf, aes(size = disease_severity,
                               color = disease_severity),
          alpha = 0.8) +
  scale_fill_viridis_d(name = "AE Region", option = "C") +
  scale_color_viridis(name = "Severity (avg galls)", option = "D", direction = -1) +
  scale_size(range = c(2, 7), name = "Severity") +
  labs(title = "Mg Disease Severity by Agro-Ecological Region") +
  theme_minimal()


#...........................................................................................
library(RColorBrewer)

ggplot() +
  geom_sf(data = aer, aes(fill = zone), color = "white", size = 0.3) +
  geom_sf(data = sites_sf, aes(size = `Disease Incidence percent`,
                               color = `Disease Incidence percent`),
          alpha = 0.9) +
  scale_fill_brewer(palette = "Pastel1", name = "AE Region") +
  scale_color_viridis(name = "Incidence (%)", option = "plasma", direction = -1) +
  scale_size(range = c(2, 8), name = "Incidence (%)") +
  labs(title = "Mg Disease Incidence (%) by Agro-Ecological Region") +
  theme_light() +
  guides(fill = guide_legend(override.aes = list(size = 5)))

ggplot() +
  geom_sf(data = aer, aes(fill = zone), color = "white", size = 0.3) +
  geom_sf(data = sites_sf, aes(size = disease_severity,
                               color = disease_severity),
          alpha = 0.9) +
  scale_fill_brewer(palette = "Pastel1", name = "AE Region") +
  scale_color_viridis(name = "Severity (avg galls)", option = "inferno", direction = -1) +
  scale_size(range = c(2, 8), name = "Severity") +
  labs(title = "Mg Disease Severity by Agro-Ecological Region") +
  theme_light() +
  guides(fill = guide_legend(override.aes = list(size = 5)))



library(RColorBrewer)
library(viridis)

ggplot() +
  geom_sf(data = aer, aes(fill = zone), color = "grey30", size = 0.3) +
  geom_sf(data = sites_sf, aes(size = `Disease Incidence percent`,
                               color = `Disease Incidence percent`),
          alpha = 0.9) +
  scale_fill_brewer(palette = "YlGnBu", name = "AE Region") +
  scale_color_viridis(name = "Incidence (%)", option = "inferno", direction = 1) +
  scale_size(range = c(2, 8), name = "Incidence (%)") +
  labs(title = "Mg Disease Incidence (%) by Agro-Ecological Region") +
  theme_minimal(base_size = 12) +
  theme(panel.background = element_rect(fill = "white"),
        panel.grid = element_line(color = "grey90"),
        legend.position = "right")

#..........................................................................................................................................................

library(ggplot2)
library(colorspace)
library(viridis)  # Make sure this is loaded

zone_pal <- qualitative_hcl(length(unique(aer$zone)), palette = "Set 3")

library(ggplot2)
library(colorspace)

zone_pal <- qualitative_hcl(length(unique(aer$zone)), palette = "Set 3")

p <- ggplot() +
  geom_sf(data = aer, aes(fill = zone), color = "grey30", size = 0.3) +
  geom_sf(data = sites_sf, aes(size = `Disease Incidence percent`,
                               color = `Disease Incidence percent`), alpha = 0.9) +
  scale_fill_manual(values = zone_pal, name = "AE Region") +
  scale_color_viridis_c(name = "Incidence (%)", option = "inferno", direction = 1) +
  scale_size(range = c(2, 8), name = "Incidence (%)") +
  labs(title = "Mg Disease Incidence (%) by Agr Ecological Region") +
  theme_minimal()

p + theme(legend.box = "horizontal")
# Define the light color palette for AE zones
zone_pal <- qualitative_hcl(length(unique(aer$zone)), palette = "Set 3")

# Plot
q <- ggplot() +
  geom_sf(data = aer, aes(fill = zone), color = "grey30", size = 0.3) +
  geom_sf(data = sites_sf, aes(size = disease_severity,
                               color = disease_severity),
          alpha = 0.9) +
  scale_fill_manual(values = zone_pal, name = "AE Region") +
  scale_color_viridis_c(name = "Severity (avg galls)", option = "magma", direction = 1) +
  scale_size(range = c(2, 8), name = "Severity") +
  labs(title = "Mg Disease Severity by Agro Ecological Region") +
  theme_minimal() +
  theme(panel.background = element_rect(fill = "white"),
        panel.grid = element_line(color = "grey90"),
        legend.position = "right")

q + theme(legend.box="horizontal")
