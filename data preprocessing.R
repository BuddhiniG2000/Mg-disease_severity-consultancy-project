library(dplyr)
library(skimr)

# Load the dataset 
data <-stat_consultancy

# Step 2: Clean and inspect data (optional but useful)
glimpse(data) # View structure
summary(data$Gall_count) # Basic stats

# Fix: Convert date_of_maturity to numeric
data <- data %>%
  mutate(
    Date_of_maturity = as.numeric(Date_of_maturity)
  )

# Step 3: Create new variables:
# - Infection status: 1 if gall count > 0, 0 otherwise
data <- data %>%
  mutate(infected = ifelse(Gall_count > 0, 1, 0))

# Step 4: Aggregate data to site level
# Grouping by Serial_No as unique site identifier

site_summary <- data %>%
  group_by(Serial_No) %>%
  summarise(
    # --- Aggregated outcomes ---
    no_of_plants = n(),  # should be 30 for each site
    infected_plants = sum(infected),  # number of infected plants
    total_galls = sum(Gall_count),    # total gall count in site
    
    # --- Calculated metrics ---
    disease_incidence = infected_plants / no_of_plants,  # proportion
    disease_severity = total_galls / no_of_plants,       # average gall count per plant
    
    # --- All site-level variables from the first row in group ---
    Province = first(Province),
    District = first(District),
    AGRO_ECO_R = first(AGRO_ECO_R),
    AGRO_ECO_Z = first(AGRO_ECO_Z),
    CLIMATIC_Z = first(CLIMATIC_Z),
    TERRAIN = first(TERRAIN),
    MAJOR_SOIL = first(MAJOR_SOIL),
    AnualRFmm = first(AnualRFmm),
    GPS_location = first(GPS_location),
    X = first(X),
    Y = first(Y),
    Season = first(Season),
    Rice_variety = first(Rice_variety),
    Date_of_maturity = first(Date_of_maturity),
    Age_DAS = first(Age_DAS),
    Stage_of_maturity = first(`Stage of maturity (Seedling - 0 to 21 days after sowing (DAS), Vegetative Stage:22 to 59 days after sowing (DAS), Reproductive Stage:60 to 95 days after sowing (DAS), Ripening Stage:96 days after sowing (DAS) to 105`),
    Prediction_susceptibility = first(`Prediction_on suseptibility of rice variety`),
    Soil_Type = first(Soil_Type),
    Rice_ecosystem = first(Rice_ecosystem),
    Irrigation = first(Irrigation),
    Topography = first(Topography),
    Flooded = first(`Flooded (Y/N)`),
    Method_of_planting = first(Method_of_planting),
    Farmer_awareness = first(`Is_the farmer_aware_of_Mg_before`)
  ) %>%
  ungroup()


# Step 5: View the new dataset
print(head(site_summary))

skim(site_summary)


# Load the writexl package (install if needed)
install.packages("writexl")  # Run this only once
library(writexl)

# Write the site_summary to an Excel file
write_xlsx(site_summary, "site_level_summary.xlsx")

write.csv(site_summary, "site_level_summary.csv")
