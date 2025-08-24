
library(dplyr)
library(skimr)

# Load the dataset 
data2 <-stat_consultancy

# - Infection status: 1 if gall count > 0, 0 otherwise
data2 <- data2 %>%
  mutate(infected = ifelse(Gall_count > 0, 1, 0))

# Step: Aggregate data to AGRO_ECO_R level (Region level)
# Aggregate by Agro-Ecological Region and calculate required metrics
region_data <- data2 %>%
  group_by(AGRO_ECO_R) %>%
  summarise(
    no_of_plants = n(),
    total_infected_plants = sum(infected),
    total_gall_count = sum(Gall_count),
    disease_incidence = (total_infected_plants / no_of_plants) * 100,
    disease_severity = total_gall_count / no_of_plants
  ) %>%
  ungroup()
    
skim(region_data)
library(writexl)

# Write the site_summary to an Excel file
write_xlsx(region_data, "region_data.xlsx")

#..............................................................................
library(tidyverse)
library(sf)
library(viridis)

# REST URL for Agro-Ecological Regions (AER) in Sri Lanka
aer_url <- "https://gisapps.nsdi.gov.lk/server/rest/services/Srilanka/Agriculture/MapServer/34/query?where=1%3D1&outFields=zone,agro_eco_r&outSR=4326&f=geojson"

# Read the geojson into an sf object
aer <- st_read(aer_url)

# Merge the AER polygons with your region-level data
aer_region <- aer %>%
  left_join(region_data, by = c("agro_eco_r" = "AGRO_ECO_R"))

# without labels 
ggplot() +
  geom_sf(data = aer_region, aes(fill = disease_incidence), color = "white", size = 0.3) +
  scale_fill_viridis_c(name = "Incidence (%)", option = "C", direction = -1, na.value = "grey90") +
  labs(title = "Meloidogyne Disease Incidence (%) by Agro-Ecological Region") +
  theme_minimal()


ggplot() +
  geom_sf(data = aer_region, aes(fill = disease_severity), color = "white", size = 0.3) +
  scale_fill_viridis_c(name = "Severity (avg galls)", option = "D", direction = -1, na.value = "grey90") +
  labs(title = "Meloidogyne Disease Severity by Agro-Ecological Region") +
  theme_minimal()



# with labels 
region_labels <- aer_region %>%
  st_point_on_surface()

ggplot() +
  geom_sf(data = aer_region, aes(fill = disease_incidence), color = "white", size = 0.3) +
  geom_sf_text(data = region_labels, aes(label = agro_eco_r), size = 3, color = "black") +
  scale_fill_viridis_c(name = "Incidence (%)", option = "C", direction = -1, na.value = "grey90") +
  labs(title = "Meloidogyne Disease Incidence (%) by Agro-Ecological Region") +
  theme_minimal()


region_labels <- aer_region %>%
  filter(!is.na(disease_incidence)) %>%     # keep only regions with data
  st_point_on_surface()

ggplot() +
  geom_sf(data = aer_region, aes(fill = disease_incidence), color = "white", size = 0.3) +
  geom_sf_text(data = region_labels, aes(label = agro_eco_r), size = 3, color = "black") +
  scale_fill_viridis_c(name = "Incidence (%)", option = "C", direction = -1, na.value = "grey90") +
  labs(title = "Meloidogyne Disease Incidence (%) by Agro-Ecological Region") +
  theme_minimal()

ggplot() +
  geom_sf(data = aer_region, aes(fill = disease_severity), color = "white", size = 0.3) +
  geom_sf_text(data = region_labels, aes(label = agro_eco_r), size = 3, color = "black") +
  scale_fill_viridis_c(name = "Severity", option = "D", direction = -1, na.value = "grey90") +
  labs(title = "Meloidogyne Disease Severity by Agro-Ecological Region") +
  theme_minimal()


# Step 1: Filter polygons with data
label_data <- aer_region %>%
  filter(!is.na(disease_incidence))  # or disease_severity if you're mapping that

# Step 2: Get label positions inside each polygon (not just largest)
region_labels <- label_data %>%
  st_cast("MULTIPOLYGON") %>%       # if needed, separate parts
  st_cast("POLYGON") %>%            # ensures each part is treated individually
  st_point_on_surface()             # get a point inside each polygon

ggplot() +
  geom_sf(data = aer_region, aes(fill = disease_incidence), color = "white", size = 0.3) +
  geom_sf_text(data = region_labels, aes(label = agro_eco_r), size = 3, color = "black") +
  scale_fill_viridis_c(name = "Incidence (%)", option = "C", direction = -1, na.value = "grey90") +
  labs(title = "Meloidogyne Disease Incidence (%) by Agro-Ecological Region") +
  theme_minimal()
