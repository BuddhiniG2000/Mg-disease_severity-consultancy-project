data <- Project_2_site_wise_data_set

data2 <- data  %>%
  drop_na()
  
  

#load packages 
library(ggplot2)
library(dplyr)

# Histogram of disease_severity
ggplot(data2, aes(x = disease_severity)) +
  geom_histogram(binwidth = 1, fill = "steelblue", color = "black", na.rm = TRUE) +
  labs(title = "Distribution of Disease Severity",
       x = "Disease Severity",
       y = "Count") +
  theme_minimal()


# severity by climate zone 
ggplot(data2, aes(x =CLIMATIC_Z , y = disease_severity)) +
  geom_boxplot(fill = "lightblue") +
  labs(title = "Disease Severity by Climate Zone", x = "Climate Zone", y = "Disease Severity") +
  theme_minimal()

# severity by agro eco zone 
ggplot(data2, aes(x = AGRO_ECO_Z, y = disease_severity)) +
  geom_boxplot(fill = "lightgreen") +
  labs(title = "Disease Severity by Agro Eco Zone", x = "Agro Eco Zone", y = "Disease Severity") +
  theme_minimal()

# severity by agro region 
ggplot(data2, aes(x =`Agro Region`  , y = disease_severity)) +
  geom_boxplot(fill = "brown") +
  labs(title = "Disease Severity by Agro region", x = "Agro region", y = "Disease Severity") +
  theme_minimal()

# severity by Annual rainfall
ggplot(data2, aes(x = AnualRFmm, y = disease_severity)) +
  geom_point(color = "darkblue") +
  geom_smooth(method = "lm", se = TRUE, color = "black") +
  labs(title = "Disease Severity vs Annual Rainfall", x = "Annual Rainfall (mm)", y = "Disease Severity") +
  theme_minimal()

# severity by rice variety 
unique(data$Rice_variety)

ggplot(data2, aes(x = Rice_variety, y = disease_severity)) +
  geom_boxplot(fill = "plum") +
  labs(title = "Disease Severity by Rice Variety", x = "Rice Variety", y = "Disease Severity") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))


# severity by date of maturity
ggplot(data2, aes(x = factor(Date_of_maturity), y = disease_severity)) +
  geom_boxplot(fill = "lightsteelblue") +
  labs(title = "Disease Severity by Date of Maturity",
       x = "Date of Maturity (Days)",
       y = "Disease Severity") +
  theme_minimal()


ggplot(data2, aes(x = factor(Date_of_maturity), y = disease_severity)) +
  geom_violin(fill = "skyblue") +
  labs(title = "Distribution of Disease Severity by Maturity Duration",
       x = "Date of Maturity (Days)",
       y = "Disease Severity") +
  theme_minimal()

#severity by age DAS
ggplot(data2, aes(x = Age_DAS, y = disease_severity)) +
  geom_point(color = "brown") +
  geom_smooth(method = "lm", se = TRUE, color = "black") +
  labs(title = "Disease Severity vs Age of Plants (DAS)", x = "Age (Days After Sowing)", y = "Disease Severity") +
  theme_minimal()


#severity by stage of maturity
ggplot(data2, aes(x = Stage_of_maturity, y = disease_severity)) +
  geom_boxplot(fill = "blue") +
  labs(title = "Disease Severity by stage of maturity", x = "stage of maturity", y = "Disease Severity") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))


#by suspectible
ggplot(data2, aes(x = Prediction_susceptibility, y = disease_severity)) +
  geom_boxplot(fill = "salmon") +
  labs(title = "Disease Severity by Predicted Susceptibility", x = "Susceptibility Prediction", y = "Disease Severity") +
  theme_minimal()

#soil type
ggplot(data2, aes(x = Soil_Type, y = disease_severity)) +
  geom_boxplot(fill = "khaki") +
  labs(title = "Disease Severity by Soil Type", x = "Soil Type", y = "Disease Severity") +
  theme_minimal()

#rice eco system
ggplot(data2, aes(x =Rice_ecosystem , y = disease_severity)) +
  geom_boxplot(fill = "plum") +
  labs(title = "Disease Severity by rice eco system", x = "rice eco system", y = "Disease Severity") +
  theme_minimal()


#irigation 
ggplot(data2, aes(x =Irrigation , y = disease_severity)) +
  geom_boxplot(fill = "maroon") +
  labs(title = "Disease Severity by rice irrigation", x = "irrigation", y = "Disease Severity") +
  theme_minimal()

#topography 
ggplot(data2, aes(x =Topography , y = disease_severity)) +
  geom_boxplot(fill = "green") +
  labs(title = "Disease Severity by topography", x = "topography", y = "Disease Severity") +
  theme_minimal()


#flooded
ggplot(data2, aes(x =Flooded , y = disease_severity)) +
  geom_boxplot(fill = "pink") +
  labs(title = "Disease Severity by flooded or not", x = "flooded or not", y = "Disease Severity") +
  theme_minimal()

#method of planting
ggplot(data2, aes(x =Method_of_planting , y = disease_severity)) +
  geom_boxplot(fill = "pink") +
  labs(title = "Disease Severity by method of planting", x = "method of planting", y = "Disease Severity") +
  theme_minimal()

#farmer awareness
ggplot(data2, aes(x =Farmer_awareness , y = disease_severity)) +
  geom_boxplot(fill = "lightcoral") +
  labs(title = "Disease Severity by Farmer awareness", x = "Farmer awareness", y = "Disease Severity") +
  theme_minimal()
