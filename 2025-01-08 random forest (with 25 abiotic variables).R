#random forest -pest abundance
#update : 2024-12-03

#needed library
library(readxl)

install.packages("randomForest")
library(randomForest)

library(tidyverse)
library(viridis)
#input needed insect and microclimate data
insect_microclimate_1214 <- read_excel("C:/Users/hp/Desktop/insect_microclimate_1214.xlsx",
                                       sheet = "insect_microclimate_1214")

colnames(insect_microclimate_1214)

summary (insect_microclimate_1214$total_abundance_log)
summary (insect_microclimate_clean)
boxplot(insect_microclimate_clean$total_abundance_log)

"daily_mean_soil_temp"                            
"daily_solar_radiation"                           
"daily_sun_hours"                                 
[83] "daily_mean_temp"                                 
[84] "daily_mean_humidity"                             
[85] "daily_precipitation"                             
[86] "daily_mean_soil_conductivity"                    
[87] "daily_mean_soil_moisture"                        
[88] "daily_high_soil_temp"                            
[89] "daily_low_soil_temp"                             
[90] "daily_start_soil_conductivity"                   
[91] "daily_end_soil_conductivity"                     
[92] "daily_high_soil_conductivity"                    
[93] "daily_low_soil_conductivity"                     
[94] "daily_start_soil_moisture"                       
[95] "daily_end_soil_moisture"                         
[96] "daily_high_soil_moisture"                        
[97] "daily_low_soil_moisture"                         
[98] "daily_low_temp"                                  
[99] "daily_high_humidity"                             
[100] "daily_low_humidity"                              
[101] "three_day_cumulative_precip"                     
[102] "precip_centered_three_day_rolling_average"       
[103] "three_day_mean_humidity"                         
[104] "humidity_centered_three_day_rolling_average"     
[105] "three_day_mean_soil_moisture"                    
[106] "soil_moisture_centered_three_day_rolling_average"
[107] "five_day_cumulative_precip"                      
[108] "seven_day_cumulative_precip"                     
[109] "ten_day_cumulative_precip"                       
[110] "five_day_mean_soil_moisture"                     
[111] "seven_day_mean_soil_moisture"                    
[112] "three_day_mean_temp"                             
[113] "five_day_mean_temp"                              
[114] "seven_day_mean_temp"                             
[115] "three_day_mean_soil_temp"                        
[116] "five_day_mean_soil_temp"                         
[117] "seven_day_mean_soil_temp"

total_insect_cat_abundance_microclimate <-insect_microclimate_1214 %>%
  select(cat_total_abundance_log, daily_mean_soil_temp,
         daily_solar_radiation, daily_sun_hours, 
         daily_mean_temp, daily_mean_humidity,
         daily_precipitation, daily_mean_soil_conductivity,
         daily_mean_soil_moisture, three_day_cumulative_precip,
         precip_centered_three_day_rolling_average, three_day_mean_humidity,
         humidity_centered_three_day_rolling_average, three_day_mean_soil_moisture,
         soil_moisture_centered_three_day_rolling_average,five_day_cumulative_precip,
         seven_day_cumulative_precip,ten_day_cumulative_precip,
         five_day_mean_soil_moisture, seven_day_mean_soil_moisture,
         three_day_mean_temp,five_day_mean_temp,seven_day_mean_temp,
         three_day_mean_soil_temp,five_day_mean_soil_temp,
         seven_day_mean_soil_temp)
colnames(total_insect_cat_abundance_microclimate)

total_insect_cat_abundance_microclimate$cat_total_abundance_log <- as.factor(total_insect_cat_abundance_microclimate$cat_total_abundance_log)


combined_pest_2024_cat_abundance_log$cat_pest_abundance_log <- as.factor(combined_pest_2024_cat_abundance_log$cat_pest_abundance_log)

anyNA(combined_pest_2024_cat_abundance_log)  # Should return FALSE

colSums(is.na(combined_pest_2024_cat_abundance_log))


#step 3 run random forest

# Set random seed for reproducibility
set.seed(123)  

# For reproducibility
total_insect_cat_abundance_rf_model <- randomForest(
  cat_total_abundance_log ~ ., 
  data = total_insect_cat_abundance_microclimate, 
  ntree = 500,        # Number of trees
  importance = TRUE   # To compute variable importance
)
# Print the model summary
print(total_insect_cat_abundance_rf_model)
varImpPlot(total_insect_cat_abundance_rf_model)

plot( total_insect_cat_abundance_microclimate_clean$cat_pest_abundance_log, 
      predict(total_insect_cat_abundance_rf_model),
      xlab = "Observed Abundance", 
      ylab = "Predicted Abundance",
      main = "Observed vs Predicted Abundance")
abline(0, 1, col = "red") # Ideal line

# Create a confusion matrix
# Extract the confusion matrix from the model
total_insect_cat_conf_matrix <- total_insect_cat_abundance_rf_model$confusion

# Convert confusion matrix to a data frame for ggplot
total_insect_cat_conf_matrix_df <- as.data.frame(as.table(total_insect_cat_conf_matrix))

colnames(total_insect_cat_conf_matrix_df) <- c("Observed", "Predicted", "Freq")

# Filter out "class.error" row from confusion matrix
total_insect_cat_conf_matrix_df <- total_insect_cat_conf_matrix_df %>% filter(Predicted != "class.error" & Observed != "class.error")


# Calculate percentages for each cell
total_insect_cat_conf_matrix_df <- total_insect_cat_conf_matrix_df %>%
  group_by(Observed) %>%
  mutate(Percentage = Freq / sum(Freq) * 100)

plot1<-ggplot(total_insect_cat_conf_matrix_df, aes(x = Predicted, y = Observed, fill = Freq)) +
  geom_tile(color = "white") +
  geom_text(aes(label = sprintf("%d (%.1f%%)", Freq, Percentage)), color = "black") +
  scale_fill_viridis(option = "C", name = "Count") +
  labs(
    title = "Confusion Matrix Heatmap",
    x = "Predicted Categories",
    y = "Observed Categories"
  ) +
  theme_classic(base_size = 10, base_family = "sans")+
  theme(plot.title=element_text(size=10, face="bold",hjust = 0.5),
        axis.title=element_text(size=10),
        axis.title.x = element_text(size=12),
        axis.title.y = element_text(size=12),
        axis.text.x = element_text(size =12),
        axis.text.y = element_text(size = 12),
        legend.position="right",
        legend.key.size = unit(12,"points"),
        legend.title = element_blank())

ggsave("random forest total abundance 20250106.png", plot = plot1, width = 20, height = 12, units = "cm", dpi = 300)+
  theme(plot.margin = margin(1, 1, 1, 1, "cm"))

library(dplyr)

# Extract the quartile values dynamically
total_abundance_log_quartiles <- quantile(insect_microclimate_clean$total_abundance_log, probs = c(0.25, 0.5, 0.75), na.rm = TRUE)

# Assign quartile values to variables for clarity
total_abundance_log_Q1 <- total_abundance_log_quartiles[1]  # 1st Quartile
total_abundance_log_Median <- total_abundance_log_quartiles[2]  # Median
total_abundance_log_Q3 <- total_abundance_log_quartiles[3]  # 3rd Quartile

# Create the new column "Level" based on the dynamic quartile values
insect_microclimate_clean <- insect_microclimate_clean %>%
  mutate(total_abundance_log_level = case_when(
    total_abundance_log < total_abundance_log_Q1 ~ "Level 1",
    total_abundance_log >= total_abundance_log_Q1 & total_abundance_log < total_abundance_log_Median ~ "Level 2",
    total_abundance_log >= total_abundance_log_Median & total_abundance_log < total_abundance_log_Q3 ~ "Level 3",
    total_abundance_log >= total_abundance_log_Q3 ~ "Level 4"
  ))

total_insect_level_abundance_microclimate_clean <-insect_microclimate_clean %>%
  select(total_abundance_log_level, daily_mean_soil_temp,
         daily_solar_radiation, daily_sun_hours, 
         daily_mean_temp, daily_mean_humidity,
         daily_precipitation, daily_mean_soil_conductivity,
         daily_mean_soil_moisture, three_day_cumulative_precip,
         precip_centered_three_day_rolling_average, three_day_mean_humidity,
         humidity_centered_three_day_rolling_average, three_day_mean_soil_moisture,
         soil_moisture_centered_three_day_rolling_average)
colnames(total_insect_level_abundance_microclimate_clean)

total_insect_level_abundance_microclimate_clean$total_abundance_log_level <- as.factor(total_insect_level_abundance_microclimate_clean$total_abundance_log_level)


combined_pest_2024_cat_abundance_log$cat_pest_abundance_log <- as.factor(combined_pest_2024_cat_abundance_log$cat_pest_abundance_log)

anyNA(combined_pest_2024_cat_abundance_log)  # Should return FALSE

colSums(is.na(combined_pest_2024_cat_abundance_log))


#step 3 run random forest

# Set random seed for reproducibility
set.seed(123)  

# For reproducibility
total_insect_level_abundance_rf_model <- randomForest(
  total_abundance_log_level ~ ., 
  data = total_insect_level_abundance_microclimate_clean, 
  ntree = 500,        # Number of trees
  importance = TRUE   # To compute variable importance
)
# Print the model summary
print(total_insect_level_abundance_rf_model)
varImpPlot(total_insect_level_abundance_rf_model)

plot( total_insect_cat_abundance_microclimate_clean$cat_pest_abundance_log, 
      predict(total_insect_cat_abundance_rf_model),
      xlab = "Observed Abundance", 
      ylab = "Predicted Abundance",
      main = "Observed vs Predicted Abundance")
abline(0, 1, col = "red") # Ideal line

# Create a confusion matrix
# Extract the confusion matrix from the model
total_insect_cat_conf_matrix <- total_insect_cat_abundance_rf_model$confusion

# Convert confusion matrix to a data frame for ggplot
total_insect_cat_conf_matrix_df <- as.data.frame(as.table(total_insect_cat_conf_matrix))

colnames(total_insect_cat_conf_matrix_df) <- c("Observed", "Predicted", "Freq")

# Filter out "class.error" row from confusion matrix
total_insect_cat_conf_matrix_df <- total_insect_cat_conf_matrix_df %>% filter(Predicted != "class.error" & Observed != "class.error")


# Calculate percentages for each cell
total_insect_cat_conf_matrix_df <- total_insect_cat_conf_matrix_df %>%
  group_by(Observed) %>%
  mutate(Percentage = Freq / sum(Freq) * 100)

plot1<-ggplot(total_insect_cat_conf_matrix_df, aes(x = Predicted, y = Observed, fill = Freq)) +
  geom_tile(color = "white") +
  geom_text(aes(label = sprintf("%d (%.1f%%)", Freq, Percentage)), color = "black") +
  scale_fill_viridis(option = "C", name = "Count") +
  labs(
    title = "Confusion Matrix Heatmap",
    x = "Predicted Categories",
    y = "Observed Categories"
  ) +
  theme_classic(base_size = 10, base_family = "sans")+
  theme(plot.title=element_text(size=10, face="bold",hjust = 0.5),
        axis.title=element_text(size=10),
        axis.title.x = element_text(size=12),
        axis.title.y = element_text(size=12),
        axis.text.x = element_text(size =12),
        axis.text.y = element_text(size = 12),
        legend.position="right",
        legend.key.size = unit(12,"points"),
        legend.title = element_blank())

ggsave("random forest total abundance.png", plot = plot1, width = 20, height = 12, units = "cm", dpi = 300)+
  theme(plot.margin = margin(1, 1, 1, 1, "cm"))

#total abundance log
total_insect_abundance_microclimate <-insect_microclimate_1214 %>%
  select(total_abundance_log, daily_mean_soil_temp,
         daily_solar_radiation, daily_sun_hours, 
         daily_mean_temp, daily_mean_humidity,
         daily_precipitation, daily_mean_soil_conductivity,
         daily_mean_soil_moisture, three_day_cumulative_precip,
         precip_centered_three_day_rolling_average, three_day_mean_humidity,
         humidity_centered_three_day_rolling_average, three_day_mean_soil_moisture,
         soil_moisture_centered_three_day_rolling_average,five_day_cumulative_precip,
         seven_day_cumulative_precip,ten_day_cumulative_precip,
         five_day_mean_soil_moisture, seven_day_mean_soil_moisture,
         three_day_mean_temp,five_day_mean_temp,seven_day_mean_temp,
         three_day_mean_soil_temp,five_day_mean_soil_temp,
         seven_day_mean_soil_temp)


#step 3 run random forest

# Set random seed for reproducibility
set.seed(123)  

# For reproducibility
total_insect_abundance_rf_model <- randomForest(
  total_abundance_log ~ ., 
  data = total_insect_abundance_microclimate, 
  ntree = 500,        # Number of trees
  importance = TRUE   # To compute variable importance
)
# Print the model summary
print(total_insect_abundance_rf_model)
varImpPlot(total_insect_abundance_rf_model)

# Calculate the R-squared value
observed <- total_insect_abundance_microclimate$total_abundance_log
predicted <- predict(total_insect_abundance_rf_model)
r_squared <- cor(observed, predicted)^2


# Calculate Mean Absolute Error (MAE)
mae <- mean(abs(observed - predicted))

# Calculate Root Mean Squared Error (RMSE)
rmse <- sqrt(mean(observed - predicted)^2)

plot( total_insect_abundance_microclimate$total_abundance_log, 
      predict(total_insect_abundance_rf_model),
      xlab = "Observed Abundance", 
      ylab = "Predicted Abundance",
      main = "Observed vs Predicted Abundance")
abline(0, 1, col = "red") # Ideal line
text(x = min(observed), 
     y = max(predicted), 
     labels = paste("R² = ", round(r_squared, 3)),
     pos = 4, # Position of the text (to the right)
     col = "blue")
text(x = min(observed), 
     y = 2.8, 
     labels = paste("MAE = ", round(mae, 3)),
     pos = 4, # Position of the text (to the right)
     col = "blue")
text(x = min(observed), 
     y = 2.6, 
     labels = paste("RMSE = ", round(rmse, 3)),
     pos = 4, # Position of the text (to the right)
     col = "blue")

# pest abundance
pest_cat_abundance_microclimate_clean <-insect_microclimate_clean %>%
  select(cat_pest_abundance_log, daily_mean_soil_temp,
         daily_solar_radiation, daily_sun_hours, 
         daily_mean_temp, daily_mean_humidity,
         daily_precipitation, daily_mean_soil_conductivity,
         daily_mean_soil_moisture, three_day_cumulative_precip,
         precip_centered_three_day_rolling_average, three_day_mean_humidity,
         humidity_centered_three_day_rolling_average, three_day_mean_soil_moisture,
         soil_moisture_centered_three_day_rolling_average)
colnames(pest_cat_abundance_microclimate_clean)

pest_cat_abundance_microclimate_clean$cat_pest_abundance_log <- as.factor(pest_cat_abundance_microclimate_clean$cat_pest_abundance_log)



#step 3 run random forest

# Set random seed for reproducibility
set.seed(123)  

# For reproducibility
pest_cat_abundance_rf_model <- randomForest(
  cat_pest_abundance_log ~ ., 
  data = pest_cat_abundance_microclimate_clean, 
  ntree = 500,        # Number of trees
  importance = TRUE   # To compute variable importance
)
# Print the model summary
print(pest_cat_abundance_rf_model)
varImpPlot(pest_cat_abundance_rf_model)


# Create a confusion matrix
# Extract the confusion matrix from the model
pest_cat_abundance_conf_matrix <- pest_cat_abundance_rf_model$confusion

# Convert confusion matrix to a data frame for ggplot
pest_cat_abundance_conf_matrix_df <- as.data.frame(as.table(pest_cat_abundance_conf_matrix))

colnames(pest_cat_abundance_conf_matrix_df) <- c("Observed", "Predicted", "Freq")

# Filter out "class.error" row from confusion matrix
pest_cat_abundance_conf_matrix_df <- pest_cat_abundance_conf_matrix_df %>% filter(Predicted != "class.error" & Observed != "class.error")


# Calculate percentages for each cell
pest_cat_abundance_conf_matrix_df <- pest_cat_abundance_conf_matrix_df %>%
  group_by(Observed) %>%
  mutate(Percentage = Freq / sum(Freq) * 100)

plot2<-ggplot(pest_cat_abundance_conf_matrix_df, aes(x = Predicted, y = Observed, fill = Freq)) +
  geom_tile(color = "white") +
  geom_text(aes(label = sprintf("%d (%.1f%%)", Freq, Percentage)), color = "black") +
  scale_fill_viridis(option = "C", name = "Count") +
  labs(
    title = "Confusion Matrix Heatmap",
    x = "Predicted Categories",
    y = "Observed Categories"
  ) +
  theme_classic(base_size = 10, base_family = "sans")+
  theme(plot.title=element_text(size=10, face="bold",hjust = 0.5),
        axis.title=element_text(size=10),
        axis.title.x = element_text(size=12),
        axis.title.y = element_text(size=12),
        axis.text.x = element_text(size =12),
        axis.text.y = element_text(size = 12),
        legend.position="right",
        legend.key.size = unit(12,"points"),
        legend.title = element_blank())

ggsave("random forest pest abundance.png", plot = plot2, width = 20, height = 12, units = "cm", dpi = 300)+
  theme(plot.margin = margin(1, 1, 1, 1, "cm"))

#pest abundance log
pest_abundance_microclimate_clean <-insect_microclimate_clean %>%
  select(pest_abundance_log, daily_mean_soil_temp,
         daily_solar_radiation, daily_sun_hours, 
         daily_mean_temp, daily_mean_humidity,
         daily_precipitation, daily_mean_soil_conductivity,
         daily_mean_soil_moisture, three_day_cumulative_precip,
         precip_centered_three_day_rolling_average, three_day_mean_humidity,
         humidity_centered_three_day_rolling_average, three_day_mean_soil_moisture,
         soil_moisture_centered_three_day_rolling_average)
colnames(pest_abundance_microclimate_clean)


#step 3 run random forest

# Set random seed for reproducibility
set.seed(123)  

# For reproducibility
pest_abundance_rf_model <- randomForest(
  pest_abundance_log ~ ., 
  data = pest_abundance_microclimate_clean, 
  ntree = 500,        # Number of trees
  importance = TRUE   # To compute variable importance
)
# Print the model summary
print(pest_abundance_rf_model)
varImpPlot(pest_abundance_rf_model)

plot( pest_abundance_microclimate_clean$pest_abundance_log, 
      predict(pest_abundance_rf_model),
      xlab = "Observed Abundance", 
      ylab = "Predicted Abundance",
      main = "Observed vs Predicted Abundance")
abline(0, 1, col = "red") # Ideal line

#----------------------------------------------------------------------------

herbivore_cat_abundance_microclimate_clean <-insect_microclimate_clean %>%
  select(cat_herbivore_abundance_log, daily_mean_soil_temp,
         daily_solar_radiation, daily_sun_hours, 
         daily_mean_temp, daily_mean_humidity,
         daily_precipitation, daily_mean_soil_conductivity,
         daily_mean_soil_moisture, three_day_cumulative_precip,
         precip_centered_three_day_rolling_average, three_day_mean_humidity,
         humidity_centered_three_day_rolling_average, three_day_mean_soil_moisture,
         soil_moisture_centered_three_day_rolling_average)
colnames(herbivore_cat_abundance_microclimate_clean)

herbivore_cat_abundance_microclimate_clean$cat_herbivore_abundance_log <- as.factor(herbivore_cat_abundance_microclimate_clean$cat_herbivore_abundance_log)



#step 3 run random forest

# Set random seed for reproducibility
set.seed(123)  

# For reproducibility
herbivore_cat_abundance_rf_model <- randomForest(
  cat_herbivore_abundance_log ~ ., 
  data = herbivore_cat_abundance_microclimate_clean, 
  ntree = 500,        # Number of trees
  importance = TRUE   # To compute variable importance
)
# Print the model summary
print(herbivore_cat_abundance_rf_model)
varImpPlot(herbivore_cat_abundance_rf_model)

plot( total_insect_cat_abundance_microclimate_clean$cat_pest_abundance_log, 
      predict(total_insect_cat_abundance_rf_model),
      xlab = "Observed Abundance", 
      ylab = "Predicted Abundance",
      main = "Observed vs Predicted Abundance")
abline(0, 1, col = "red") # Ideal line

# Create a confusion matrix
# Extract the confusion matrix from the model
herbivore_cat_conf_matrix <- herbivore_cat_abundance_rf_model$confusion

# Convert confusion matrix to a data frame for ggplot
herbivore_cat_conf_matrix_df <- as.data.frame(as.table(herbivore_cat_conf_matrix))

colnames(herbivore_cat_conf_matrix_df) <- c("Observed", "Predicted", "Freq")

# Filter out "class.error" row from confusion matrix
herbivore_cat_conf_matrix_df <- herbivore_cat_conf_matrix_df %>% filter(Predicted != "class.error" & Observed != "class.error")


# Calculate percentages for each cell
herbivore_cat_conf_matrix_df <- herbivore_cat_conf_matrix_df %>%
  group_by(Observed) %>%
  mutate(Percentage = Freq / sum(Freq) * 100)

plot3<-ggplot(herbivore_cat_conf_matrix_df, aes(x = Predicted, y = Observed, fill = Freq)) +
  geom_tile(color = "white") +
  geom_text(aes(label = sprintf("%d (%.1f%%)", Freq, Percentage)), color = "black") +
  scale_fill_viridis(option = "C", name = "Count") +
  labs(
    title = "Confusion Matrix Heatmap",
    x = "Predicted Categories",
    y = "Observed Categories"
  ) +
  theme_classic(base_size = 10, base_family = "sans")+
  theme(plot.title=element_text(size=10, face="bold",hjust = 0.5),
        axis.title=element_text(size=10),
        axis.title.x = element_text(size=12),
        axis.title.y = element_text(size=12),
        axis.text.x = element_text(size =12),
        axis.text.y = element_text(size = 12),
        legend.position="right",
        legend.key.size = unit(12,"points"),
        legend.title = element_blank())

ggsave("random forest herbivore abundance.png", plot = plot3, width = 20, height = 12, units = "cm", dpi = 300)+
  theme(plot.margin = margin(1, 1, 1, 1, "cm"))

#herbivore abundance log
herbivore_abundance_microclimate_clean <-insect_microclimate_clean %>%
  select(herbivore_abundance_log, daily_mean_soil_temp,
         daily_solar_radiation, daily_sun_hours, 
         daily_mean_temp, daily_mean_humidity,
         daily_precipitation, daily_mean_soil_conductivity,
         daily_mean_soil_moisture, three_day_cumulative_precip,
         precip_centered_three_day_rolling_average, three_day_mean_humidity,
         humidity_centered_three_day_rolling_average, three_day_mean_soil_moisture,
         soil_moisture_centered_three_day_rolling_average)
colnames(herbivore_abundance_microclimate_clean)


#step 3 run random forest

# Set random seed for reproducibility
set.seed(123)  

# For reproducibility
herbivore_abundance_rf_model <- randomForest(
  herbivore_abundance_log ~ ., 
  data = herbivore_abundance_microclimate_clean, 
  ntree = 500,        # Number of trees
  importance = TRUE   # To compute variable importance
)
# Print the model summary
print(herbivore_abundance_rf_model)
varImpPlot(herbivore_abundance_rf_model)

plot( herbivore_abundance_microclimate_clean$herbivore_abundance_log, 
      predict(herbivore_abundance_rf_model),
      xlab = "Observed Abundance", 
      ylab = "Predicted Abundance",
      main = "Observed vs Predicted Abundance")
abline(0, 1, col = "red") # Ideal line

#----------------------------------------------------------------------------
#pest abundance log
# Select only relevant columns


combined_pest_2024_abundance_log <- combined_pest_2024 %>%
  select(-Date, -week,-`weed management`,-`growing season`, -block, -plot, -`sampling square`,
         -pest_shannon,-pest_simpson,-pest_abundance,-cat_pest_shannon,-cat_pest_abundance_log,-five_day_mean__humidity_lag,
         -five_day_mean_humidity_lag,
         -five_day_accumulated_precip_lag,-five_day_accumulated_soil_temp,
         -five_day_mean_precip_lag,-five_day_mean_soil_moisture,
         -five_day_mean_humidity,-five_day_mean_soil_moisture_lag,
         -five_day_accumulated_soil_temp_lag,-five_day_mean_soil_conductivity,
         -five_day_mean_soil_conductivity_lag,-five_day_mean_temp,
         -five_day_mean_temp_lag,-five_day_accumulated_temp,
         -five_day_mean_soil_temp,-five_day_mean_soil_temp_lag,
         -five_day_accumulated_temp_lag,-three_day_mean_precip_lag,
         -three_day_mean_soil_moisture,-three_day_mean_soil_conductivity,
         -three_day_mean_humidity,-three_day_accumulated_temp,
         -three_day_mean_soil_temp,-three_day_accumulated_soil_temp,
         -daily_precipitation)


colnames(combined_pest_2024_abundance_log)




#step 3 run random forest

# Set random seed for reproducibility
set.seed(123)  

# For reproducibility
combined_pest_2024_abundance_log_rf_model <- randomForest(
  pest_abundance_log ~ ., 
  data = combined_pest_2024_abundance_log, 
  ntree = 500,        # Number of trees
  importance = TRUE   # To compute variable importance
)
# Print the model summary
print(combined_pest_2024_abundance_log_rf_model)
varImpPlot(combined_pest_2024_abundance_log_rf_model)

plot(combined_pest_2024_abundance_log$pest_abundance_log, 
     predict(combined_pest_2024_abundance_log_rf_model),
     xlab = "Observed Abundance", 
     ylab = "Predicted Abundance",
     main = "Observed vs Predicted Abundance")
abline(0, 1, col = "red") # Ideal line

# Create a confusion matrix
# Extract the confusion matrix from the model
conf_matrix <- cat_pest_2024_abundance_log_rf_model$confusion

# Convert confusion matrix to a data frame for ggplot
conf_matrix_df <- as.data.frame(as.table(conf_matrix))

colnames(conf_matrix_df) <- c("Observed", "Predicted", "Freq")

# Filter out "class.error" row from confusion matrix
conf_matrix_df <- conf_matrix_df %>% filter(Predicted != "class.error" & Observed != "class.error")
install.packages("viridis")
library(viridis)
ggplot(conf_matrix_df, aes(x = Predicted, y = Observed, fill = Freq)) +
  geom_tile(color = "white") +
  geom_text(aes(label = Freq), color = "black") +
  scale_fill_viridis(option = "C", name = "Count") +
  labs(
    title = "Confusion Matrix Heatmap",
    x = "Predicted Categories",
    y = "Observed Categories"
  ) +
  theme_minimal()

# Calculate percentages for each cell
conf_matrix_df <- conf_matrix_df %>%
  group_by(Observed) %>%
  mutate(Percentage = Freq / sum(Freq) * 100)

plot1<-ggplot(conf_matrix_df, aes(x = Predicted, y = Observed, fill = Freq)) +
  geom_tile(color = "white") +
  geom_text(aes(label = sprintf("%d (%.1f%%)", Freq, Percentage)), color = "black") +
  scale_fill_viridis(option = "C", name = "Count") +
  labs(
    title = "Confusion Matrix Heatmap",
    x = "Predicted Categories",
    y = "Observed Categories"
  ) +
  theme_classic(base_size = 10, base_family = "sans")+
  theme(plot.title=element_text(size=10, face="bold",hjust = 0.5),
        axis.title=element_text(size=10),
        axis.title.x = element_text(size=12),
        axis.title.y = element_text(size=12),
        axis.text.x = element_text(size =12),
        axis.text.y = element_text(size = 12),
        legend.position="right",
        legend.key.size = unit(12,"points"),
        legend.title = element_blank())

ggsave("random forest pest abundance.png", plot = plot1, width = 20, height = 12, units = "cm", dpi = 300)+
  theme(plot.margin = margin(1, 1, 1, 1, "cm"))



library(caret)

# Define parameters for cross-validation
control <- trainControl(method = "cv", number = 5)
tuned_rf <- train(
  cat_abundance_log_new ~ ., 
  data = combined_total_2024_cat_abundance_few, 
  method = "rf",
  trControl = control,
  tuneGrid = expand.grid(mtry = sqrt(ncol(combined_total_2024_cat_abundance_few))),
  ntree = c(100, 200, 500, 1000)  # Test different ntree values
)

# Print the results
print(tuned_rf)


tuneRF(combined_total_2024_cat_abundance_few[, -1], 
       combined_total_2024_cat_abundance_few$cat_abundance_log_new)

plot(combined_total_2024_cat_abundance_few$cat_abundance_log, 
     predict(combined_total_2024_cat_abundance_few_rf_model),
     xlab = "Observed Abundance", 
     ylab = "Predicted Abundance",
     main = "Observed vs Predicted Abundance")
abline(0, 1, col = "red") # Ideal line



combined_total_2024_abundance_rf_model <- randomForest(
  abundance_log ~ ., 
  data = combined_total_2024_abundance, 
  ntree = 500,        # Number of trees
  importance = TRUE   # To compute variable importance
)
# Print the model summary
print(combined_total_2024_abundance_rf_model)
varImpPlot(combined_total_2024_abundance_rf_model)

tuneRF(combined_total_2024_cat_abundance[, -1], 
       combined_total_2024_cat_abundance$cat_abundance_log)


varImpPlot(combined_total_2024_cat_abundance_rf_model)



rf_optimized <- randomForest(
  cat_abundance_log ~ ., 
  data = combined_total_2024_cat_abundance, 
  ntree = 500, 
  mtry = 4, 
  importance = TRUE
)
print(rf_optimized)
varImpPlot(rf_optimized)
importance(rf_optimized)

cor(combined_total_2024_cat_abundance[, sapply(combined_total_2024_cat_abundance, is.numeric)])


colnames(combined_total_2024_cat_abundance)

library(caret)
control <- rfeControl(functions = rfFuncs, method = "cv", number = 5)
results <- rfe(
  combined_total_2024_cat_abundance[, -1], 
  combined_total_2024_cat_abundance$cat_abundance_log, 
  sizes = c(5,10,15,20,30,40, 45, 50), 
  rfeControl = control
)
results


# Get the selected variables for the top 20 model
selected_vars_20 <- predictors(results, subset = 20)
print(selected_vars_20)

# Get the selected variables for the top 40 model
selected_vars_40 <- predictors(results, subset = 40)
print(selected_vars_40)

# Extract the selected variables for the top 20 model
selected_vars_40 <- predictors(results)  # Extract all selected variables
selected_vars_40 <- selected_vars_20[1:40]  # Limit to the top 20
print(selected_vars_40)


# Model with top 20 variables
rf_top_20 <- randomForest(
  cat_abundance_log ~ ., 
  data = combined_total_2024_cat_abundance[, c(selected_vars_20, "cat_abundance_log")],
  ntree = 500,
  importance = TRUE
)
print(rf_top_20)

# Model with top 40 variables
rf_top_40 <- randomForest(
  cat_abundance_log ~ ., 
  data = combined_total_2024_cat_abundance[, c(selected_vars_40, "cat_abundance_log")],
  ntree = 500,
  mtry = 12,
  importance = TRUE
)
print(rf_top_40)

tuneRF(
  combined_total_2024_cat_abundance[, c(selected_vars_40, "cat_abundance_log")],
  combined_total_2024_cat_abundance$cat_abundance_log
)




# Plot actual vs predicted values
plot(combined_total_2024_cat_abundance$cat_abundance_log, 
     predict(combined_total_2024_cat_abundance_rf_model),
     xlab = "Observed Abundance", 
     ylab = "Predicted Abundance",
     main = "Observed vs Predicted Abundance")
abline(0, 1, col = "red") # Ideal line


confusion_matrix <- table(
  Observed = combined_total_2024_cat_abundance$cat_abundance_log, 
  Predicted = predict(combined_total_2024_cat_abundance_rf_model, combined_total_2024_cat_abundance)
)
print(confusion_matrix)

install.packages("caret")
install.packages("pdp")
library(caret)
confusionMatrix(confusion_matrix)

library(pdp)
partialPlot(combined_total_2024_cat_abundance_rf_model, combined_total_2024_cat_abundance, "daily_mean_temp")


# Plot residuals



#step 4 evaluate variable abiotic factors

# View variable importance
importance <- importance(rf_model)

# Plot variable importance
varImpPlot(rf_model)

#step 5 Hyperparameter tuning
tuneRF(
  combined_insect_2024_spring_data_clean[, -which(names(combined_insect_2024_spring_data_clean) == "abundance_log")], 
  combined_insect_2024_spring_data_clean$abundance_log,
  ntreeTry = 500,
  stepFactor = 1.5,
  improve = 0.01
)

#Predict (Optional)

# Create new data (if available)
new_data <- combined_insect_2024_spring_data_clean[1:5, -which(names(combined_insect_2024_spring_data_clean) == "abundance_log")]

# Predict abundance
predictions <- predict(rf_model, newdata = new_data)
print(predictions)

#step 7 Optional: Feature Selection
# Filter out variables with low importance
important_vars <- rownames(importance[importance[, "IncNodePurity"] > threshold, ])
reduced_data <- combined_insect_2024_spring_data_clean[, c("abundance_log", important_vars)]


# Select and reshape relevant data
long_data <- insect_microclimate_clean %>%
  select(total_abundance_log,herbivore_abundance_log, carnivore_abundance_log, omnivore_abundance_log, 
         detritivore_abundance_log,pest_abundance_log,weed_pest_abundance_log, pollinator_abundance_log, 
         natural_enemy_abundance_log,
         beneficial_abundance_log,ants_abundance_log, pest_no_ants_log,natural_enemy_no_ants_log,
         beneficial_no_ants_log) %>%
  pivot_longer(cols = everything(), 
               names_to = "Insect_Role", 
               values_to = "Abundance_Log")

# Create the boxplot
ggplot(long_data, aes(x = Insect_Role, y = Abundance_Log)) +
  geom_boxplot(outlier.shape = NA, alpha = 0.5) +
  geom_jitter(width = 0.2, size = 2, alpha = 0.7) +
  theme_minimal() +
  labs(title = "Boxplot of Log-Transformed Abundance by Insect Role",
       x = "Insect Role",
       y = "Log-Transformed Abundance") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

# Improve the plot readability

# Create shorter names for insect roles
long_data <- long_data %>%
  mutate(Insect_Role = recode(Insect_Role,
                              "total_abundance_log" = "Total insect",
                              "herbivore_abundance_log" = "Herbivore",
                              "carnivore_abundance_log" = "Carnivore",
                              "omnivore_abundance_log" = "Omnivore",
                              "detritivore_abundance_log" = "Detritivore",
                              "pest_abundance_log" = "Pest",
                              "weed_pest_abundance_log" = "Pest of weeds",
                              "pollinator_abundance_log" = "Pollinator",
                              "natural_enemy_abundance_log" = "Natural enemy",
                              "beneficial_abundance_log" = "Beneficial insects",
                              "pest_no_ants_log" = "Pest without ants",
                              "natural_enemy_no_ants_log" = "Natural enemy without ants",
                              "beneficial_no_ants_log" = "Beneficial insects without ants",
                              "ants_abundance_log" = "Ants"))

# Reorder the roles by median abundance
long_data$Insect_Role <- factor(long_data$Insect_Role,
                                levels = long_data %>%
                                  group_by(Insect_Role) %>%
                                  summarize(Median_Abundance = median(Abundance_Log, na.rm = TRUE)) %>%
                                  arrange(desc(Median_Abundance)) %>%
                                  pull(Insect_Role))

# Improved plot
ggplot(long_data, aes(x = Insect_Role, y = Abundance_Log, fill = Insect_Role)) +
  geom_violin(trim = TRUE, alpha = 0.5, color = "black", scale = "width") + # Narrow violins
  geom_boxplot(width = 0.1, alpha = 0.8, color = "darkred", outlier.shape = NA) + # Highlight boxplots
  theme_minimal(base_size = 14) +
  scale_fill_brewer(palette = "Set3") + # Use a color palette
  labs(title = "Log-Transformed Abundance by Insect Role",
       x = "",
       y = expression("Insects abundance " ~ log[10](counts + 1))) +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1, size = 12),
    legend.position = "none", # Remove redundant legend
    plot.title = element_text(size = 16, face = "bold")
  )

