library(dplyr)
library(purrr)
library(fs)
library(ggplot2)
# library(tidyverse)
# library(RColorBrewer)
# library(grid)
# library(DescTools)
library(ggrepel)
library(gridExtra)


# Function to read and process CSV files
read_process_csv <- function(file_path, version, variable) {
  data <- read.csv(file_path)  # You can adjust read.csv options if needed
  data$Version <- version
  data$Variable <- variable
  return(data)
}

# Function to read CSV files from specified subfolders
read_in_csvs <- function(main_folder, subfolder_names) {
  data_list <- list()
  
  for (version in subfolder_names) {
    version_path <- path(main_folder, version)
    
    for (variable in list.files(version_path, full.names = TRUE)) {
      if (dir_exists(variable)) {
        csv_files <- dir(variable, pattern = "predicted_delaytreat_forrasters_bym_relax_CIs.csv$", full.names = TRUE)
        
        for (csv_file in csv_files) {
          data <- read_process_csv(csv_file, version, basename(variable))
          data_list <- append(data_list, list(data))
        }
      }
    }
  }
  
  return(bind_rows(data_list))
}


#what is new in of the code is that consistent scale
main_folder <- "/mnt/Z/Jailos/new_runx/Delay"
# subfolder_names <- c("Relax_delay", "Strict_delay")  # Add other subfolder names as needed
subfolder_names <- c("Over_48hr_delay", "Over_24hr_delay")  # Add other subfolder names as needed
combined_data <- read_in_csvs(main_folder, subfolder_names) %>% dplyr::select(-c(X, year_id))




# Print the first few rows of the combined data frame
head(combined_data)

####correction for who_subregions before plotting
# Assuming your dataframe is named df, replace it with your actual dataframe name
# antimalusage_covariates<- read.csv('wrong_subregions_antimalusage_covariates.csv')
# df <- antimalusage_covariates %>%
#   mutate(who_subregion = case_when(
#     location_name == "Sao Tome And Principe" ~ "AFRO-C",
#     location_name == "Algeria" ~ "AFRO-W",
#     location_name == "Cape Verde" ~ "AFRO-W",
#     location_name == "Zambia" ~ "AFRO-S",
#     location_name == "Malawi" ~ "AFRO-S",
#     location_name == "Mozambique" ~ "AFRO-S",
#     who_subregion == "AFRO-W" ~ "AFRO-C",
#     who_subregion == "AFRO-C" ~ "AFRO-W",
#     TRUE ~ who_subregion  # Keep other values as they are
#   ))
# 
# write.csv(df, "antimalusage_covariates.csv")

# Calculate the mean values of preddelay_map by Version, Variable, and year
mean_data <- combined_data %>%
  group_by(Version, Variable, year) %>%
  summarise(mean_preddelay_map = mean(preddelay_map))

# Create the line plot
ggplot(mean_data, aes(x = year, y = mean_preddelay_map, color = Variable, group = Variable)) +
  geom_line() +
  geom_point() +
  labs(x = "Year", y = "Propotional delay", color = "Variable") +
  facet_wrap(~ Version, nrow = 1) +  # Facet by Version
  ggtitle("Mean delay by Year, Duration, and Variable")

ggsave("Delay/plots/delay_by_duration_variable.png", width = 10, height = 6, dpi = 300)  


# Create a plot with loess smoothing
ggplot(mean_data, aes(x = year, y = mean_preddelay_map, color = Variable, group = Variable)) +
  #geom_line() +
  #geom_point() +
  geom_smooth(method = "loess", se = FALSE, span = 0.3) +  # Add loess smoothing line
  labs(x = "Year", y = "Proportional delay", color = "Variable") +
  facet_wrap(~ Version, nrow = 1) +  # Facet by Version
  ggtitle("Mean delay by Year, Duration, and Variable")
ggsave("Delay/plots/delay_by_duration_variable_smoothed.png", width = 10, height = 6, dpi = 300)  

####regions
# Calculate the mean values of preddelay_map by Version, Variable, and year
  # Calculate the mean values of preddelay_map by Version, Variable, and year
  mean_data <- combined_data %>%
  group_by(Version, Variable, year) %>%
  summarise(mean_preddelay_map = mean(preddelay_map))

# Create a line plot with consistent colors for each Variable and different line types for each Version
ggplot(mean_data, aes(x = year, y = mean_preddelay_map, linetype = Version, group = paste(Variable, Version))) +
  geom_smooth(aes(color = Variable), size = 1, se = FALSE, span = 0.4) +
  # geom_line(aes(color = Variable), size = 1) +
  labs(x = "Year", y = "Proportional Delay", color = "Variable", linetype = "Version") +
  ggtitle("Proportional delay by Year, Duration and Variable") +
  scale_color_manual(values = c(
    "age_high" = "blue",
    "age_low" = "red",
    # "female" = "seagreen2",
    # "male" = "purple",
    "inc" = "orange",
    "inc_high" = "pink",
    "inc_low" = "brown",
    "rural.data" = "gray",
    "ses_high_quintile" = "darkgreen",
    "ses_high_score" = "violet",
    "ses_low_quintile" = "darkblue",
    "ses_low_score" = "darkred",
    "urban.data" = "green"
  )) +
  scale_linetype_manual(values = c("Over_24hr_delay" = "solid", "Over_48hr_delay" = "dashed"),
                        labels = c("Over_24hr_delay" = "After 24 hrs", "Over_48hr_delay" = "After 48 hrs"))  # Specify line types and labels
ggsave("Delay/plots/delay_by_duration_variable_single_plot.png", width = 10, height = 6, dpi = 300)


# Create the plot with loess smoothing
ggplot(mean_data, aes(x = year, y = mean_preddelay_map, linetype = Version, group = paste(Variable, Version))) +
  #geom_line(aes(color = Variable), size = 1) +
  geom_smooth(aes(color = Variable), method = "loess", formula = y ~ x, se = FALSE, span = 0.4) +  # Add loess smoothing
  labs(x = "Year", y = "Proportional Delay", color = "Variable", linetype = "Version") +
  ggtitle("Proportional delay by Year, Duration and Variable") +
  scale_color_manual(values = c(
    "age_high" = "blue",
    "age_low" = "red",
    # "female" = "seagreen2",
    # "male" = "purple",
    "inc" = "orange",
    "inc_high" = "pink",
    "inc_low" = "brown",
    "rural.data" = "gray",
    "ses_high_quintile" = "darkgreen",
    "ses_high_score" = "violet",
    "ses_low_quintile" = "darkblue",
    "ses_low_score" = "darkred",
    "urban.data" = "green"
  )) +
  scale_linetype_manual(values = c("Over_24hr_delay" = "solid", "Over_48hr_delay" = "dashed"),
                        labels = c("Over_24hr_delay" = "After 24 hrs", "Over_48hr_delay" = "After 48 hrs"))
ggsave("Delay/plots/delay_by_duration_variable_single_plot_smoothed.png", width = 10, height = 6, dpi = 300)

####### collecting 
# Filter data for the "Strict_delay" version
strict_data <- combined_data %>%
filter(Version == "Over_24hr_delay")

# Calculate the mean values of preddelay_map by Variable and Year
mean_strict_data <- strict_data %>%
  # filter(Variable == 'urban.data'| Variable == 'ses_high_score'| Variable == 'rural.data'| Variable == 'ses_low_score'| Variable == 'female'| Variable == 'male') %>% 
  filter(Variable == 'urban.data'| Variable == 'ses_high_score'| Variable == 'rural.data'| Variable == 'ses_low_score') %>% 
    group_by(who_subregion, Variable, year) %>%
  summarise(mean_preddelay_map = mean(preddelay_map))

# Create the line plot
ggplot(mean_strict_data, aes(x = year, y = mean_preddelay_map, color = Variable, group = Variable)) +
  geom_smooth(size = 1, se = FALSE, span = 0.2) + #you can remove things inside and do just goem_line
  # geom_line() +
  labs(x = "Year", y = "Mean Treatment delay", color = "Variable") +
  facet_wrap(~who_subregion, ncol = 5)+
  ggtitle("Proportion of delay after 24hrs")
ggsave("Delay/plots/strict_delay.png", width = 10, height = 6, dpi = 300) 


# Filter data for the "Relax_delay" version
relax_data <- combined_data %>%
filter(Version == "Over_48hr_delay")

# Calculate the mean values of preddelay_map by Variable and Year
mean_relax_data <- relax_data %>%
  # filter(Variable == 'inc'| Variable == 'urban.data'| Variable == 'rural.data'| Variable == 'age_high'| Variable == 'age_low') %>%
  filter(Variable == 'urban.data'| Variable == 'ses_high_score'| Variable == 'rural.data'| Variable == 'ses_low_score') %>% 
    group_by(who_subregion, Variable, year) %>%
  summarise(mean_preddelay_map = mean(preddelay_map))

# Create the line plot
ggplot(mean_relax_data, aes(x = year, y = mean_preddelay_map, color = Variable, group = Variable)) +
  geom_smooth(size = 1, se = FALSE, span = 0.3) +
  # geom_line() +
  labs(x = "Year", y = "Mean Treatment delay", color = "Variable") +
  facet_wrap(~who_subregion, ncol = 5)+
  ggtitle("Proportion of delay after 48hrs")
ggsave("Delay/plots/relax_delay.png", width = 10, height = 6, dpi = 300) 



# Calculate the mean values of preddelay_map by Variable, Year, and Version
mean_data <- combined_data %>%
  # filter(Variable != 'cases.high', Variable != 'cases.low',Variable != 'age_high1', Variable != 'age_low1') %>% 
  # filter(Variable == 'inc'| Variable == 'urban.data'| Variable == 'rural.data'| Variable == 'ses_high_score'| Variable == 'ses_low_score') %>% 
  filter(Variable == 'urban.data'| Variable == 'ses_high_score'| Variable == 'rural.data'| Variable == 'ses_low_score') %>%
  group_by(Version, Variable, year, who_subregion) %>%
  summarise(mean_preddelay_map = mean(preddelay_map))

# Define manual color mappings and variable labels
# variable_colors <- c('urban.data' = 'blue', 'rural.data' = 'green','ses_high_score' = 'purple','ses_low_score' = 'orange')
# Create the line plot with smoothing
ggplot(mean_data, aes(x = year, y = mean_preddelay_map, color = Variable, group = Variable)) +
  # geom_line() +
  #geom_point() +
  geom_smooth(method = "loess", se = FALSE, span = 0.2) + # Use "lm" method
  labs(x = "Year", y = "Mean Treatment delay", color = "Variable") +
  facet_grid(Version ~ who_subregion, scales = "free_y") +  # Facet by Version and who_subregion
  # facet_grid(who_subregion~Version, scales = "free_y") +  # Facet by Version and who_subregion
  ggtitle("Mean proportion of delay") +
  theme(strip.text = element_text(size = 10, face = "bold"))+  # Adjust facet labels 
  scale_y_continuous(limits = c(0.1, 0.8))  # Set y-limits
# scale_color_manual(values = variable_colors, labels = variable_labels)
ggsave("Delay/plots/compare_strict_vs_relax_by_region.png", width = 10, height = 6, dpi = 300)


# # Calculate the mean values of preddelay_map by Variable, Year, and Version
# mean_data <- combined_data %>%
#   filter(Variable == 'inc'| Variable == 'urban.data'| Variable == 'rural.data'| Variable == 'ses_high_score'| Variable == 'ses_low_score') %>% 
#   group_by(Version, Variable, year, who_subregion) %>%
#   summarise(mean_preddelay_map = mean(preddelay_map))
# 
# # Create the line plot with smoothing
# ggplot(mean_data, aes(x = year, y = mean_preddelay_map, color = Variable, group = Variable)) +
#   # geom_line() +
#   labs(x = "Year", y = "Proportion of Treatment delay", color = "Variable") +
#   facet_grid(Version ~ who_subregion, scales = "free_y") +
#   ggtitle("Treatment delay delay by WHO sub-regions") +
#   theme(strip.text = element_text(size = 10, face = "bold")) +
#   geom_smooth(method = "loess", se = FALSE)  # Uncomment and specify smoothing method
# ggsave("Delay/plots/plot3a.png", width = 10, height = 6, dpi = 300) 

# ######################
# # Calculate the mean values of preddelay_map by Variable, Year, and Version
# mean_data <- combined_data %>%
#   filter(Variable == 'inc'| Variable == 'urban.data'| Variable == 'rural.data'| Variable == 'ses_high_score'| Variable == 'ses_low_score') %>% 
#   group_by(Version, Variable, year, who_subregion) %>%
#   summarise(mean_preddelay_map = mean(preddelay_map))
# 
# # Create the line plot with smoothing and confidence bands
# ggplot(mean_data, aes(x = year, y = mean_preddelay_map, color = Variable, group = Variable)) +
#   geom_point() +
#   labs(x = "Year", y = "Mean Treatment delay", color = "Variable") +
#   facet_grid(Version ~ who_subregion, scales = "free_y") +
#   ggtitle("Mean proportion of delay") +
#   theme(strip.text = element_text(size = 10, face = "bold")) +
#   geom_smooth(method = "loess", se = TRUE)# +  # Add confidence bands
# #geom_ribbon(aes(ymin = ..y - ..se, ymax = ..y + ..se, fill = Variable), alpha = 0.2, inherit.aes = FALSE)  # Add confidence bands with matching colors
########################


# # Calculate the mean values of preddelay_map by Variable, Year, and Version
mean_data <- combined_data %>%
  filter(Variable == 'inc'| Variable == 'urban.data'| Variable == 'rural.data'| Variable == 'ses_high_score'| Variable == 'ses_low_score') %>%
  # filter( Variable == 'urban.data'| Variable == 'rural.data'| Variable == 'age_high'| Variable == 'age_low') %>%
  group_by(Version, Variable, year, who_subregion) %>%
  summarise(mean_preddelay_map = mean(preddelay_map))
# #geom_ribbon(aes(ymin = ..y - ..se, ymax = ..y + ..se), alpha = 0.2, inherit.aes = FALSE)  # Add confidence bands

# Define manual color mappings and variable labels
variable_colors <- c('inc' = 'red', 'urban.data' = 'blue', 'rural.data' = 'seagreen','ses_high_score' = 'purple','ses_low_score' = 'orange')
variable_labels <- c('inc' = 'Pop-wide','urban.data' = 'Urban Pop', 'rural.data' = 'Rural Pop', 'ses_high_score' = 'High SES', 'ses_low_score' = 'Low SES')

# Create the line plot with smoothing and confidence bands
ggplot(mean_data, aes(x = year, y = mean_preddelay_map, group = Variable)) +
  labs(x = "Year", y = "Proportional Treatment delay") +
  facet_grid(Version ~ who_subregion, scales = "free_y") +
  ggtitle("Malaria Treatment delay") +
  theme(strip.text = element_text(size = 10, face = "bold")) +
  geom_smooth(aes(color = Variable), method = "loess", se = TRUE, span= 0.4) +
  scale_color_manual(values = variable_colors, labels = variable_labels)+
  scale_y_continuous(limits = c(0.1, 0.8))

ggsave("Delay/plots/location_vs_weath_score.png", width = 10, height = 6, dpi = 300) 


####plots for ASTMH poster
# # Calculate the mean values of preddelay_map by Variable, Year, and Version
mean_data <- combined_data %>%
  filter(Variable == 'inc'| Variable == 'urban.data'| Variable == 'rural.data'| Variable == 'ses_high_score'| Variable == 'ses_low_score', Version=='Over_24hr_delay') %>%
  # filter( Variable == 'urban.data'| Variable == 'rural.data'| Variable == 'age_high'| Variable == 'age_low') %>%
  group_by(Version, Variable, year, who_subregion) %>%
  summarise(mean_preddelay_map = mean(preddelay_map))
# #geom_ribbon(aes(ymin = ..y - ..se, ymax = ..y + ..se), alpha = 0.2, inherit.aes = FALSE)  # Add confidence bands

# Define manual color mappings and variable labels
variable_colors <- c('inc' = 'red', 'urban.data' = 'blue', 'rural.data' = 'seagreen','ses_high_score' = 'purple','ses_low_score' = 'orange')
variable_labels <- c('inc' = 'Pop-wide','urban.data' = 'Urban Pop', 'rural.data' = 'Rural Pop', 'ses_high_score' = 'High SES', 'ses_low_score' = 'Low SES')

# Create the line plot with smoothing and confidence bands
ggplot(mean_data, aes(x = year, y = mean_preddelay_map, group = Variable)) +
  labs(x = "Year", y = "Proportional Treatment delay") +
  facet_grid('' ~ who_subregion, scales = "free_y") +
  ggtitle("Malaria Treatment delay") +
  theme(strip.text = element_text(size = 8, face = "bold")) +
  geom_smooth(aes(color = Variable), method = "loess", se = TRUE, span= 0.4) +
  scale_color_manual(values = variable_colors, labels = variable_labels)+
  scale_y_continuous(limits = c(0.1, 0.8))#+
  # coord_flip()

ggsave("Delay/plots/location_vs_weath_score_specialxx.png", width = 10, height = 3, dpi = 300)



####plots for ASTMH poster
# # Calculate the mean values of preddelay_map by Variable, Year, and Version
mean_data <- combined_data %>%
  filter(Variable == 'inc'| Variable == 'urban.data'| Variable == 'rural.data'| Variable == 'ses_high_score'| Variable == 'ses_low_score', Version=='Over_24hr_delay') %>%
  group_by(Version, Variable, year, who_subregion) %>%
  summarise(mean_preddelay_map = mean(preddelay_map))

# Define manual color mappings and variable labels
variable_colors <- c('inc' = 'red', 'urban.data' = 'blue', 'rural.data' = 'seagreen','ses_high_score' = 'purple','ses_low_score' = 'orange')
variable_labels <- c('inc' = 'Pop-wide','urban.data' = 'Urban Pop', 'rural.data' = 'Rural Pop', 'ses_high_score' = 'High SES', 'ses_low_score' = 'Low SES')

# Create the line plot with smoothing and confidence bands
ggplot(mean_data, aes(x = year, y = mean_preddelay_map, group = Variable)) +
  labs(x = "Year", y = "Proportional Treatment delay") +
  facet_grid(who_subregion ~ ., scales = "free_y", switch = "y") +  # Facet by who_subregion
  ggtitle("Malaria Treatment delay") +
  theme(strip.text = element_text(size = 10, face = "bold")) +
  geom_smooth(aes(color = Variable), method = "loess", se = TRUE, span= 0.4) +
  scale_color_manual(values = variable_colors, labels = variable_labels)+
  scale_y_continuous(limits = c(0.5, 0.75)) +  # Adjust y-axis limits
  theme(strip.background = element_blank()) +  # Remove the background from facet labels
  theme(axis.text.y = element_text(hjust = 1))  # Move who_subregion labels to the right side

ggsave("Delay/plots/location_vs_weath_score_special4.png", width = 5, height = 10, dpi = 300)


# Calculate the mean values of preddelay_map by Variable, Year, and Version
mean_data <- combined_data %>%
  filter(Variable == 'inc'| Variable == 'urban.data'| Variable == 'rural.data'| Variable == 'ses_high_score'| Variable == 'ses_low_score', Version=='Over_24hr_delay') %>%
  group_by(Version, Variable, year, who_subregion) %>%
  summarise(mean_preddelay_map = mean(preddelay_map))

# Define manual color mappings and variable labels
variable_colors <- c('inc' = 'red', 'urban.data' = 'blue', 'rural.data' = 'seagreen','ses_high_score' = 'purple','ses_low_score' = 'orange')
variable_labels <- c('inc' = 'Pop-wide','urban.data' = 'Urban Pop', 'rural.data' = 'Rural Pop', 'ses_high_score' = 'High SES', 'ses_low_score' = 'Low SES')

# Create the line plot with smoothing and confidence bands
ggplot(mean_data, aes(x = year, y = mean_preddelay_map, group = Variable)) +
  labs(x = "Year", y = "Proportional Treatment delay") +
  facet_grid(who_subregion ~ ., scales = "free_y", switch = "y") +  # Facet by who_subregion
  ggtitle("Malaria Treatment delay") +
  theme(strip.text = element_text(size = 10, face = "bold")) +
  geom_smooth(aes(color = Variable), method = "loess", se = TRUE, span= 0.4) +
  scale_color_manual(values = variable_colors, labels = variable_labels)+
  scale_y_continuous(limits = c(0.5, 0.75)) +  # Adjust y-axis limits
  theme(strip.background = element_blank(),strip.placement = "right") +  # Remove the background from facet labels
  theme(axis.text.y = element_text(hjust = 1))  # Move who_subregion labels to the right side


####plots for ASTMH poster
# Calculate the mean values of preddelay_map by Variable, Year, and Version
mean_data <- combined_data %>%
  filter(Variable == 'inc'| Variable == 'urban.data'| Variable == 'rural.data'| Variable == 'ses_high_score'| Variable == 'ses_low_score', Version=='Over_24hr_delay') %>%
  group_by(Version, Variable, year, who_subregion) %>%
  summarise(mean_preddelay_map = mean(preddelay_map))

# Define manual color mappings and variable labels
variable_colors <- c('inc' = 'red', 'urban.data' = 'blue', 'rural.data' = 'seagreen','ses_high_score' = 'purple','ses_low_score' = 'orange')
variable_labels <- c('inc' = 'Pop-wide','urban.data' = 'Urban Pop', 'rural.data' = 'Rural Pop', 'ses_high_score' = 'High SES', 'ses_low_score' = 'Low SES')

# Create the line plot with smoothing and confidence bands
ggplot(mean_data, aes(x = year, y = mean_preddelay_map, group = Variable)) +
  labs(x = "Year", y = "Proportional Treatment delay") +
  facet_grid(who_subregion ~ ., scales = "free_y", switch = "y") + 
  ggtitle("Malaria Treatment delay") +
  theme(strip.text = element_text(size = 10, face = "bold"), strip.placement = 'outside') +
  geom_smooth(aes(color = Variable), method = "loess", se = TRUE, span= 0.4) +
  scale_color_manual(values = variable_colors, labels = variable_labels)+
  scale_y_continuous(limits = c(0.5, 0.75))

#########wealth###############

# # Calculate the mean values of preddelay_map by Variable, Year, and Version
mean_data <- combined_data %>%
  filter(Variable == 'ses_high_score'| Variable == 'ses_low_score') %>%
  # filter( Variable == 'urban.data'| Variable == 'rural.data'| Variable == 'age_high'| Variable == 'age_low') %>%
  group_by(Version, Variable, year, who_subregion) %>%
  summarise(mean_preddelay_map = mean(preddelay_map))
# Define manual color mappings and variable labels
variable_colors <- c('ses_high_score' = 'purple','ses_low_score' = 'orange')
variable_labels <- c('ses_high_score' = 'High SES', 'ses_low_score' = 'Low SES')

# Create the line plot with smoothing and confidence bands
ggplot(mean_data, aes(x = year, y = mean_preddelay_map, group = Variable)) +
  labs(x = "Year", y = "Proportional Treatment delay") +
  facet_grid(Version ~ who_subregion, scales = "free_y") +
  ggtitle("Subregional Malaria Treatment delay") +
  theme(strip.text = element_text(size = 10, face = "bold")) +
  geom_smooth(aes(color = Variable), method = "loess", se = TRUE, span = 0.4) +
  scale_color_manual(values = variable_colors, labels = variable_labels)+
  scale_y_continuous(limits = c(0.1, 0.8))
ggsave("Delay/plots/weath_score.png", width = 10, height = 6, dpi = 300) 


#########location_rural vs urban###############

# # Calculate the mean values of preddelay_map by Variable, Year, and Version
mean_data <- combined_data %>%
  filter(  Variable == 'urban.data'| Variable == 'rural.data') %>%
  # filter( Variable == 'urban.data'| Variable == 'rural.data'| Variable == 'age_high'| Variable == 'age_low') %>%
  group_by(Version, Variable, year, who_subregion) %>%
  summarise(mean_preddelay_map = mean(preddelay_map))
# Define manual color mappings and variable labels
# variable_colors <- c('urban.data' = 'blue', 'rural.data' = 'seagreen')
variable_colors <- c('urban.data' = 'purple', 'rural.data' = 'orange')
variable_labels <- c('urban.data' = 'Urban Pop', 'rural.data' = 'Rural Pop')

# Create the line plot with smoothing and confidence bands
ggplot(mean_data, aes(x = year, y = mean_preddelay_map, group = Variable)) +
  labs(x = "Year", y = "Proportional Treatment delay") +
  facet_grid(Version ~ who_subregion, scales = "free_y") +
  ggtitle("Malaria Treatment delay") +
  theme(strip.text = element_text(size = 10, face = "bold")) +
  geom_smooth(aes(color = Variable), method = "loess", se = TRUE, span = 0.4) +
  scale_color_manual(values = variable_colors, labels = variable_labels)+
  scale_y_continuous(limits = c(0.1, 0.8))
ggsave("Delay/plots/location_score.png", width = 10, height = 6, dpi = 300) 


##################################
# # # Calculate the mean values of preddelay_map by age_months vs age years
# mean_data <- combined_data %>%
#   filter(Variable == 'inc'| Variable == 'age_low'| Variable == 'age_low1'| Variable == 'age_high'| Variable == 'age_high1') %>%
#   # filter( Variable == 'urban.data'| Variable == 'rural.data'| Variable == 'age_high'| Variable == 'age_low') %>%
#   group_by(Version, Variable, year, who_subregion) %>%
#   summarise(mean_preddelay_map = mean(preddelay_map))
# 
# # Define manual color mappings and variable labels
# variable_colors <- c('inc' = 'red', 'age_low' = 'blue', 'age_low1' = 'green','age_high' = 'purple','age_high1' = 'orange')
# variable_labels <- c('inc' = 'pop_wide','age_low' = 'younger_kidsY', 'age_low1' = 'younger_kidsM', 'age_high' = 'older_kidsY', 'age_high1' = 'older_kidsM')
# 
# # Create the line plot with smoothing and confidence bands
# ggplot(mean_data, aes(x = year, y = mean_preddelay_map, group = Variable)) +
#   labs(x = "Year", y = "Proportional Treatment delay") +
#   facet_grid(Version ~ who_subregion, scales = "free_y") +
#   ggtitle("Malaria Treatment delay Child months vs Years") +
#   theme(strip.text = element_text(size = 10, face = "bold")) +
#   geom_smooth(aes(color = Variable), method = "loess", se = TRUE) +
#   scale_color_manual(values = variable_colors, labels = variable_labels)
# 
# ggsave("Delay/plots/age_months_vs_years.png", width = 10, height = 6, dpi = 300) 

######################################################################################
##################################
# # Calculate the mean values of preddelay_map by Variable, Year, and Version
mean_data <- combined_data %>%
  filter(Variable == 'inc'| Variable == 'age_low'| Variable == 'age_high') %>%
  # filter( Variable == 'urban.data'| Variable == 'rural.data'| Variable == 'age_high'| Variable == 'age_low') %>%
  group_by(Version, Variable, year, who_subregion) %>%
  summarise(mean_preddelay_map = mean(preddelay_map))

# Define manual color mappings and variable labels
variable_colors <- c('inc' = 'orangered', 'age_low' = 'blue','age_high' = 'purple')
variable_labels <- c('inc' = 'Pop-wide','age_low' = 'Younger kids', 'age_high' = 'Older kids')

# Create the line plot with smoothing and confidence bands
ggplot(mean_data, aes(x = year, y = mean_preddelay_map, group = Variable)) +
  labs(x = "Year", y = "Proportional Treatment delay") +
  facet_grid(Version ~ who_subregion, scales = "free_y") +
  ggtitle("Malaria Treatment delay by age-group") +
  theme(strip.text = element_text(size = 10, face = "bold")) +
  # geom_point() + #activate to have points
  geom_smooth(aes(color = Variable), method = "loess", se = TRUE) +
  scale_color_manual(values = variable_colors, labels = variable_labels)+
scale_y_continuous(limits = c(0.1, 0.8))
ggsave("Delay/plots/delay by age-group.png", width = 10, height = 6, dpi = 300) 

####################age only##############
# # Calculate the mean values of preddelay_map by Variable, Year, and Version
mean_data <- combined_data %>%
  filter(Variable == 'age_low'| Variable == 'age_high') %>%
  # filter( Variable == 'urban.data'| Variable == 'rural.data'| Variable == 'age_high'| Variable == 'age_low') %>%
  group_by(Version, Variable, year, who_subregion) %>%
  summarise(mean_preddelay_map = mean(preddelay_map))

# Define manual color mappings and variable labels
variable_colors <- c('age_low' = 'orangered','age_high' = 'purple')
variable_labels <- c('age_low' = 'Younger kids', 'age_high' = 'Older kids')

# Create the line plot with smoothing and confidence bands
ggplot(mean_data, aes(x = year, y = mean_preddelay_map, group = Variable)) +
  labs(x = "Year", y = "Proportional Treatment delay") +
  facet_grid(Version ~ who_subregion, scales = "free_y") +
  ggtitle("Malaria Treatment delay by age-group") +
  theme(strip.text = element_text(size = 10, face = "bold")) +
  # geom_point() + #activate to have points
  geom_smooth(aes(color = Variable), method = "loess", se = TRUE, span = 0.4) +
  scale_color_manual(values = variable_colors, labels = variable_labels)+
scale_y_continuous(limits = c(0.1, 0.8))
ggsave("Delay/plots/delay by age.png", width = 10, height = 6, dpi = 300) 

#############################incidence levels#########################################################

# # Calculate the mean values of preddelay_map by Variable, Year, and Version
mean_data <- combined_data %>%
   filter(Variable %in% c('inc', 'inc_low', 'inc_high')) %>%
  # filter( Variable == 'urban.data'| Variable == 'rural.data'| Variable == 'age_high'| Variable == 'age_low') %>%
  group_by(Version, Variable, year, who_subregion) %>%
  summarise(mean_preddelay_map = mean(preddelay_map))

# Define manual color mappings and variable labels
variable_colors <- c('inc' = 'orangered', 'inc_low' = 'seagreen','inc_high' = 'purple')
variable_labels <- c('inc' = 'whole region','inc_low' = 'Low burden', 'inc_high' = 'High burden')

# Create the line plot with smoothing and confidence bands
ggplot(mean_data, aes(x = year, y = mean_preddelay_map, group = Variable)) +
  labs(x = "Year", y = "Proportional Treatment delay") +
  facet_grid(Version ~ who_subregion, scales = "free_y") +
  ggtitle("Malaria Treatment delay by transmission group") +
  theme(strip.text = element_text(size = 10, face = "bold")) +
  # geom_point() + #activate to have points
  geom_smooth(aes(color = Variable), method = "loess", se = TRUE, span = 0.4) +
  scale_color_manual(values = variable_colors, labels = variable_labels) +
 scale_y_continuous(limits = c(0.1, 0.9))
# ggsave("Delay/plots/delay by transmission.png", width = 10, height = 6, dpi = 300) 

#############################incidence levels2#########################################################

# # Calculate the mean values of preddelay_map by Variable, Year, and Version
mean_data <- combined_data %>%
  mutate(Variable= case_when(
    Variable=='inc_low' ~ "comb",
    Variable=='inc_high' ~ "comb",
    TRUE ~ Variable  )) %>% 
   filter(Variable %in% c('inc', 'comb')) %>%
  group_by(Version, Variable, year, who_subregion) %>%
  summarise(mean_preddelay_map = mean(preddelay_map))

# Define manual color mappings and variable labels
variable_colors <- c('inc' = 'orangered', 'comb' = 'purple')
variable_labels <- c('inc' = 'Single model','comb' = 'Ensemble')

# Create the line plot with smoothing and confidence bands
ggplot(mean_data, aes(x = year, y = mean_preddelay_map, group = Variable)) +
  labs(x = "Year", y = "Proportional Treatment delay") +
  facet_grid(Version ~ who_subregion, scales = "free_y") +
  ggtitle("Malaria Treatment delay by transmission group") +
  theme(strip.text = element_text(size = 10, face = "bold")) +
  # geom_point() + #activate to have points
  geom_smooth(aes(color = Variable), method = "loess", se = TRUE, span =0.4) +
  scale_color_manual(values = variable_colors, labels = variable_labels)+
  scale_y_continuous(limits = c(0.1, 0.8))
# ggsave("Delay/plots/delay by transmission ensemble model vs combined.png", width = 10, height = 6, dpi = 300) 


# # Calculate the mean values of preddelay_map by Variable, Year, and Version
mean_data <- combined_data %>%
  mutate(Variable= case_when(
    Variable=='inc_low' ~ "comb",
    Variable=='inc_high' ~ "comb",
    TRUE ~ Variable  )) %>% 
  filter(Variable %in% c('comb')) %>%
  group_by(Version, Variable, year, who_subregion) %>%
  summarise(mean_preddelay_map = mean(preddelay_map))

# Define manual color mappings and variable labels
variable_colors <- c('comb' = 'orangered')
variable_labels <- c('comb' = 'Ensemble')

# Create the line plot with smoothing and confidence bands
ggplot(mean_data, aes(x = year, y = mean_preddelay_map, group = Variable)) +
  labs(x = "Year", y = "Proportional Treatment delay") +
  # facet_grid(Version ~ who_subregion, scales = "free_y") +
  facet_wrap(~ Version, nrow = 2) +  # Facet by Version
  ggtitle("Ensemble Treatment delay by transmission group") +
  theme(strip.text = element_text(size = 10, face = "bold")) +
  # geom_point() + #activate to have points
  geom_smooth(aes(color = Variable), method = "loess", se = TRUE, span = 0.4) +
  scale_color_manual(values = variable_colors, labels = variable_labels)+
  scale_y_continuous(limits = c(0.1, 0.8))+
  theme(legend.position = 'none')
# ggsave("Delay/plots/delay by transmission ensemble model.png", width = 5, height =8, dpi = 300) 
#############################incidence levels#########################################################

# ##all
# # Calculate the mean values of preddelay_map by Variable, Year, and Version
# mean_data <- combined_data %>%
#   # filter(Variable == 'inc'| Variable == 'urban.data'| Variable == 'rural.data'| Variable == 'ses_high_score'| Variable == 'ses_low_score') %>%
#   group_by(Version, Variable, year, who_subregion) %>%
#   summarise(mean_preddelay_map = mean(preddelay_map))
# 
# # Create the line plot with smoothing and confidence bands
# ggplot(mean_data, aes(x = year, y = mean_preddelay_map, color = Variable, group = Variable)) +
#   #geom_line() +
#   labs(x = "Year", y = "Proportional Treatment delay", color = "Variable") +
#   facet_grid(Version ~ who_subregion, scales = "free_y") +
#   ggtitle("Malaria Treatment delay") +
#   theme(strip.text = element_text(size = 10, face = "bold")) +
#   geom_smooth(method = "loess", se = TRUE, span = 0.4)# +  # Add confidence bands
# # geom_ribbon(aes(ymin = ..y - ..se, ymax = ..y + ..se), alpha = 0.2, inherit.aes = FALSE)  # Add confidence bands
# ggsave("Delay/plots/plot5a.png", width = 10, height = 6, dpi = 300)


#############################################################
############phase two############Figure_delay_all_facet_countries
#############################################################
#######This script creates plots for use as stand alone script after the models have been run


if (Sys.info()["sysname"] == "Linux") {
  root <- "/mnt/Z/"
} else {
  root <- "Z:/"
}

  am.cov.data <- read.csv('/mnt/Z/Jailos/new_runx/antimalusage_covariates.csv') %>%
    group_by(location_name, year) %>%
    # summarise(year_id = mean(year_id)) %>%
    summarise(year_id = mean(year)) %>%
    filter(year > 2005)
  
  df <- combined_data %>%
    left_join(am.cov.data, by = c("location_name", "year"))
  
  # Rest of the code for data manipulation and plotting
  ## data for plotting Effective Treatment - no points.
  pop <- read.csv(paste0(root, "GBD2020/Processing/Stages/07_Effective_Treatment_Global_Pixel/effective_treatment_with_an_antimalarial/Code/population.country.year.csv")) %>% dplyr::select(-c(X))
  
  ## Config file [few manipulation]
  
  config <- read.csv(paste(root, "Config_Data/National_Config_Data.csv", sep = ""))
  config <- config[,c(1,4)] # get countryname, iso3
  
  #######################
  # Manipulation - Wrong Afro-subregion
  zanzibar <- data.frame(MAP_Country_Name = "Zanzibar", ISO3 = "ZAN") # Zanzibar is  separated so add this to the config file.
  config <- rbind(config, zanzibar)
  config$MAP_Country_Name[config$MAP_Country_Name == "Swaziland"] <- "Eswatini"
  config$MAP_Country_Name[config$MAP_Country_Name == "East Timor"] <- "Timor-Leste"
  
  ###############################################
   # Join with config to get ISO
  df <- left_join(df, config, by = c("location_name" = "MAP_Country_Name"))

    ## fix eSwatini match
  sum(is.na(df$ISO3)) # must be 0
  
  ## Make treatment delay  population weighted
  ## population file is wide not long, change this
  library(tidyr)
  pop_long <- gather(pop, year, population, population.1991:population.2022)
  pop_long$year <- substring(pop_long$year, 12) ## remove the word population from year col
  pop_long$year <- as.numeric(pop_long$year)
  pop_long <- pop_long %>% filter(year>2005)# %>% View()
  # names(pop_long)[2] <- "MAP_Country_Name"
  names(pop_long)[1] <- "MAP_Country_Name"
  
  # Clean Country names to m,athc names in other files
  pop_long$MAP_Country_Name[pop_long$MAP_Country_Name == "Congo"] <- "Republic Of Congo"
  pop_long$MAP_Country_Name[pop_long$MAP_Country_Name == "Democratic Republic of the Congo"] <- "Democratic Republic Of The Congo"
  pop_long$MAP_Country_Name[pop_long$MAP_Country_Name == "Swaziland"] <- "Eswatini"
  pop_long$MAP_Country_Name[pop_long$MAP_Country_Name == "Côte d'Ivoire"] <- "Cote d'Ivoire" 
  pop_long$MAP_Country_Name[pop_long$MAP_Country_Name == "CÃ´te d'Ivoire"] <- "Cote d'Ivoire" ## new
  
  ## Join this info onto the df. With Country names but if names are poor hard to fix.
  # Match on ISO codes, these are easier to fix
  pop_long <- left_join(pop_long, config, by = 'MAP_Country_Name')
  
  # Check the countries
  country.list<-unique(pop_long$MAP_Country_Name)
  
  sum(is.na(pop_long$ISO3)) # must be 0
  sum(is.na(pop_long$who_subregion)) # must be 0
  sum(is.na(pop_long$MAP_Country_Name)) # must be 0
  
  # pop_long <- pop_long[,-1] # remove id col
  # Merge 
  df_all <- left_join(df, pop_long, by = c('location_name' = 'MAP_Country_Name', 'year', 'ISO3'))
  names(df_all)[3] <- "MAP_Country_Name"
  length(unique(df_all$MAP_Country_Name))
  
  ### ------- Plotting ----------- ###
  # ### Trend of delay for each country Categorised by WHO Sub regions ####
  # df <-  df_all %>% 
  #   filter(Variable %in% c('inc'), Version=='Over_48hr_delay') %>%
  #   # filter(Variable %in% c('inc')) %>% 
  #   group_by(who_subregion)
  # 
  # plot.list <- list()
  # 
  # regions <- sort(unique(df$who_subregion)) ## who_subregion
  # 
  # for(x in 1:length(regions)) {
  #   i <- unique(regions)[x]
  #   
  #   #colourCount = length(unique(df$location_name[df$who_subregion==i]))
  #   colourCount = length(unique(df$MAP_Country_Name[df$who_subregion == i]))
  #   getPalette = colorRampPalette(brewer.pal(9, "Set1"))
  #   
  #   plot_df <- df[df$who_subregion == i,]
  #   
  #   plot <- ggplot() +
  #     # geom_line(
  #     geom_smooth(
  #       data = plot_df,
  #       aes(x = year, y = preddelay_map, colour = ISO3, span = 0.4),
  #       #preddelay_map
  #       size = 1,
  #       arrow = arrow(length = unit(0.01, 'npc'))
  #     ) +
  #     #geom_point(data = plot_df_sub, aes(x = yadapted, y = preddelay_map, colour = ISO3), shape = 16, size = 3)+
  #     geom_text_repel(
  #       data = plot_df %>% filter(year == last(year)),
  #       aes(
  #         label = ISO3,
  #         x = year,
  #         y = preddelay_map,
  #         color = ISO3
  #       ),
  #       # force        = 0.5,
  #       #segment.colour = "black",
  #       #segment.alpha = 0.5,
  #       segment.size = 0.5,
  #       nudge_x = 2.0,
  #       #nudge_y = 0.2,
  #       #direction = "both",
  #       hjust        = 1.1
  #     ) +
  #     scale_colour_manual(values = getPalette(colourCount),
  #                         "Country",
  #                         guide = "none") +
  #     scale_y_continuous(limits = c(0.0, 0.6)) +
  #     # scale_y_continuous(limits = c(0, 1)) +
  #     #scale_y_continuous(breaks = c(0.0,10,20,30,40,50,60))+
  #     #scale_x_continuous(limits=c(2000,2022))+
  #     xlab("Year") +
  #     ylab("% Malaria Treatment Delay") + #
  #     ggtitle(i) +
  #     theme_bw()
  #   
  #   plot.list[[x]] <- plot
  #   
  # }
  # 
  # # Save Figure Format1 - 1/page
  # pdf('Delay/plots/Figure_delay_subregions.pdf', width = 12, height = 8)
  # grid.arrange(plot.list[[1]], plot.list[[2]], plot.list[[3]], plot.list[[4]], plot.list[[5]],ncol = 3)
  # dev.off()
  # 
  ###########################clean it ##################################################
  ############################## Strict criteria########################################
  df <- df_all %>% 
    filter(Variable %in% c('inc'), Version == 'Over_24hr_delay') %>%
    group_by(who_subregion)
  
  plot.list <- list()
  regions <- sort(unique(df$who_subregion)) ## who_subregion
  
  for(x in 1:length(regions)) {
    i <- unique(regions)[x]
    colourCount = length(unique(df$MAP_Country_Name[df$who_subregion == i]))
    getPalette = colorRampPalette(brewer.pal(9, "Set1"))
    plot_df <- df[df$who_subregion == i,]
    plot <- ggplot() +
      geom_smooth(
        data = plot_df,
        aes(x = year, y = preddelay_map, colour = ISO3),
        size = 1,
        se = FALSE, span = 0.4) +  # Remove shaded areas
      # geom_line( #for unsmoothed lines
      #   data = plot_df,
      #   aes(x = year, y = preddelay_map, colour = ISO3),
      #   size = 1
      # ) +
      geom_text_repel(
        data = plot_df %>% filter(year == last(year)),
        aes(label = ISO3,
            x = year,
            y = preddelay_map,
            color = ISO3),
        segment.size = 0.5,
        nudge_x = 2.0,
        hjust = 1.1
      ) +
      scale_colour_manual(values = getPalette(colourCount), "Country", guide = "none") +
      scale_y_continuous(limits = c(0.1, 0.9)) +
      xlab("") +
      ylab("% Malaria Treatment Delay") +
      ggtitle(i) +
      theme_bw(base_size = 12)  # Adjust the base_size as needed
    plot.list[[x]] <- plot
  }
  
  # Save Figure Format1 - 1/page
  pdf('Delay/plots/Figure_delay_subregions_strict_s.pdf', width = 13, height = 8)
  grid.arrange(plot.list[[1]], plot.list[[2]], plot.list[[3]], plot.list[[4]], plot.list[[5]],ncol = 3)
  dev.off()
  
  # Arrange and save all the plots in a single PNG file with specified dimensions and resolution
  png('Delay/plots/Figure_delay_subregions_strict_s.png', width = 1600, height = 1000, res = 150)  # Adjust dimensions and resolution as needed
  grid.arrange(grobs = plot.list, ncol = 3)  # Arrange plots in a grid
  dev.off()
  
  
############################## relaxed criteria########################################
  df <- df_all %>% 
    filter(Variable %in% c('inc'), Version == 'Over_48hr_delay') %>%
    group_by(who_subregion)
  
  plot.list <- list()
  regions <- sort(unique(df$who_subregion)) ## who_subregion
  
  for(x in 1:length(regions)) {
    i <- unique(regions)[x]
    colourCount = length(unique(df$MAP_Country_Name[df$who_subregion == i]))
    getPalette = colorRampPalette(brewer.pal(9, "Set1"))
    plot_df <- df[df$who_subregion == i,]
    plot <- ggplot() +
      geom_smooth(
        data = plot_df,
        aes(x = year, y = preddelay_map, colour = ISO3),
        size = 1,
        se = FALSE, span = 0.3) +  # Remove shaded areas
      # geom_line( #for unsmoothed lines
      #     data = plot_df,
      #     aes(x = year, y = preddelay_map, colour = ISO3),
      #     size = 1
      # ) +
      geom_text_repel(
        data = plot_df %>% filter(year == last(year)),
        aes(label = ISO3,
            x = year,
            y = preddelay_map,
            color = ISO3),
        segment.size = 0.5,
        nudge_x = 2.0,
        hjust = 1.1
      ) +
      scale_colour_manual(values = getPalette(colourCount), "Country", guide = "none") +
      scale_y_continuous(limits = c(0, 0.9)) +
      xlab("Year") +
      ylab("% Malaria Treatment Delay") +
      ggtitle(i) +
      theme_bw(base_size = 12)  # Adjust the base_size as needed
    plot.list[[x]] <- plot
  }
  
    # Save Figure Format1 - 1/page
  pdf('Delay/plots/Figure_delay_subregions_relax.pdf', width = 13, height = 8)
  grid.arrange(plot.list[[1]], plot.list[[2]], plot.list[[3]], plot.list[[4]], plot.list[[5]],ncol = 3)
  dev.off()
  
  # Arrange and save all the plots in a single PNG file with specified dimensions and resolution
  png('Delay/plots/Figure_delay_subregions_relax.png', width = 1600, height = 1000, res = 150)  # Adjust dimensions and resolution as needed
  grid.arrange(grobs = plot.list, ncol = 3)  # Arrange plots in a grid
  dev.off()
  
  
  #######################shorter code#####################################

  # Filter and group your data
  df_filtered <- df_all %>%
    filter(Variable %in% c('inc'), Version == 'Over_24hr_delay') %>%
    group_by(who_subregion)
  
  # Define a color palette
  colourCount <- length(unique(df_filtered$MAP_Country_Name))
  getPalette <- colorRampPalette(brewer.pal(9, "Set1"))(colourCount)
  
  # Create an empty list to store the plots for each subregion
  plot.list <- list()
  
  # Iterate through each subregion
  for (subregion in unique(df_filtered$who_subregion)) {
    plot_df <- df_filtered %>%
      filter(who_subregion == subregion)
    
    means <- plot_df %>%
      group_by(year) %>%
      summarise(mean_value = mean(preddelay_map))
    
    plot <- ggplot(plot_df, aes(x = year, y = preddelay_map, color = ISO3)) +
      geom_smooth(size = 0.8, se = FALSE, span = 0.4) +
      geom_text_repel(
        data = plot_df %>% filter(year == max(year)),
        aes(label = ISO3),
        segment.size = 0.5,
        nudge_x = 2.0,
        hjust = 1.1,
        size = 2  # Adjust the text size here
      ) +
      geom_smooth(data = means, aes(x = year, y = mean_value), color = "black",  size = 1.5, se = TRUE, span = 0.4) +
      scale_colour_manual(values = getPalette, guide = "none") +
      scale_y_continuous(limits = c(0.0, 0.9)) +
      xlab("") +
      ylab("% Malaria Treatment Delay") +
      ggtitle(paste("Subregion:", subregion)) +
      # theme(axis.text = element_text(size = 8))+
      theme_bw()+
      theme(axis.text = element_text(size = 10),  # Adjust the axis label text size here
            plot.title = element_text(size = 10))  # Adjust the title text size here
    
    # Append each plot to the plot.list
    plot.list[[subregion]] <- plot
  }
  
  # Save the plots
  pdf('Delay/plots/Figure_delay_subregions.pdf', width = 13, height = 8)
  grid.arrange(grobs = plot.list, ncol = 3)
  dev.off()
  
  png('Delay/plots/Figure_delay_subregions.png', width = 1600, height = 1000, res = 150)
  grid.arrange(grobs = plot.list, ncol = 3)
  dev.off()
  

#######*****
#######*
#######*# Filter your data
# Function to create an individual plot for a subregion
create_subregion_plot <- function(subregion, df_filtered, getPalette) {
  plot_df <- df_filtered %>%
    filter(who_subregion == subregion)
  
  means <- plot_df %>%
    group_by(year) %>%
    summarise(mean_value = mean(preddelay_map))
  
  # Get the label for the final year region mean
  final_year_label <- paste("Mean:", round(means$mean_value[nrow(means)], 2))
  
  plot <- ggplot(plot_df, aes(x = year, y = preddelay_map, color = ISO3)) +
    # geom_line(size = 1, arrow = arrow(length = unit(0.01, 'npc'))) +
    geom_smooth(size = 1, se = FALSE, span = 0.4) +
    geom_text_repel(
      data = plot_df %>% filter(year == max(year)),
      aes(label = ISO3),
      segment.size = 0.5,
      nudge_x = 2.0,
      hjust = 1.1
    ) +
    # geom_line(data = means, aes(x = year, y = mean_value), linetype = "dashed", color = "black", size = 1.5) +
    geom_smooth(data = means, aes(x = year, y = mean_value), color = "grey35", size = 2, span=0.4) +  # Add mean line
    # facet_wrap(who_subregion)+ # Add mean line
    scale_colour_manual(values = getPalette, guide = "none") +
    scale_y_continuous(limits = c(0.0, 0.9)) +
    xlab("Year") +
    ylab("Proportion Delay") +
    ggtitle(paste("Subregion:", subregion, final_year_label)) +  # Add final year label to title
    theme_bw()
  
  return(plot)
}

##############filter the data for 
# Filter your data
df_filtered <- df_all %>%
  filter(Variable %in% c('inc'), Version == 'Over_48hr_delay')

# Define a color palette
colourCount <- length(unique(df_filtered$MAP_Country_Name))
getPalette <- colorRampPalette(brewer.pal(9, "Set1"))(colourCount)

# Create the plots
pdf('Delay/plots/Figure_delay_48hr.pdf', width = 12, height = 8)

for (subregion in unique(df_filtered$who_subregion)) {
  plot <- create_subregion_plot(subregion, df_filtered, getPalette)
  print(plot)
  
}

dev.off()

# Arrange and save all the plots in a single PNG file with specified dimensions and resolution
png('Delay/plots/Figure_delay_48hr.png', width = 1600, height = 1000, res = 150)  # Adjust dimensions and resolution as needed
grid.arrange(grobs = plot.list, ncol = 3)  # Arrange plots in a grid
dev.off()

# Rest of the saving and plotting code
pdf('Delay/plots/Figure_delay_subregions48.pdf', width = 12, height = 8)

# Create a list of plots for the second set of code
plot_list <- lapply(unique(df_filtered$who_subregion), function(subregion) {
  create_subregion_plot(subregion, df_filtered, getPalette)
})

grid.arrange(grobs = plot_list, ncol = 3)

graphics.off()


##############filter the data for 
# Filter your data
df_filtered <- df_all %>%
  filter(Variable %in% c('inc'), Version == 'Over_24hr_delay')

# Define a color palette
colourCount <- length(unique(df_filtered$MAP_Country_Name))
getPalette <- colorRampPalette(brewer.pal(9, "Set1"))(colourCount)


# Arrange and save all the plots in a single PNG file with specified dimensions and resolution
png('Delay/plots/Figure_delay_subregions24hr.png', width = 1600, height = 1000, res = 150)  # Adjust dimensions and resolution as needed
grid.arrange(grobs = plot.list, ncol = 3)  # Arrange plots in a grid
dev.off()

# # Create the plots-page per plot
# pdf('Delay/plots/Figure_delay_subregionsxx.pdf', width = 12, height = 8)
# 
# for (subregion in unique(df_filtered$who_subregion)) {
#   plot <- create_subregion_plot(subregion, df_filtered, getPalette)
#   print(plot)
# }
# 
# dev.off()

# Rest of the saving and plotting code
pdf('Delay/plots/Figure_delay_subregions24.pdf', width = 12, height = 8)

# Create a list of plots for the second set of code
plot_list <- lapply(unique(df_filtered$who_subregion), function(subregion) {
  create_subregion_plot(subregion, df_filtered, getPalette)
})

grid.arrange(grobs = plot_list, ncol = 3)

graphics.off()


##########################another version with all on one page##################

# Function to create an individual plot for a subregion
create_subregion_plot <- function(subregion, df_filtered, getPalette, version) {
  plot_df <- df_filtered %>%
    filter(who_subregion == subregion, Version == version)
  
  means <- plot_df %>%
    group_by(year) %>%
    summarise(mean_value = mean(preddelay_map))
  
  # Get the label for the final year region mean
  final_year_label <- paste("Mean =", round(means$mean_value[nrow(means)], 2))
  
  plot <- ggplot(plot_df, aes(x = year, y = preddelay_map, color = ISO3)) +
    # geom_line(size = 1, arrow = arrow(length = unit(0.01, 'npc'))) +
    geom_smooth(size = 0.8, se = FALSE, span = 0.4) +
    geom_text_repel(
      data = plot_df %>% filter(year == max(year)),
      aes(label = ISO3),
      segment.size = 0.5,
      nudge_x = 2.0,
      hjust = 1.1
    ) +
    # geom_line(data = means, aes(x = year, y = mean_value), color = "gray35", size = 1.5) +  # Add mean line
    geom_smooth(data = means, aes(x = year, y = mean_value), color = "grey35", size = 2, span=0.4) +  # Add mean line
    scale_colour_manual(values = getPalette, guide = "none") +
    scale_y_continuous(limits = c(0.0, 0.9)) +
    xlab("") +
    ylab("% Proportional Delay") +
    ggtitle(paste(subregion, final_year_label, ":", version)) +  # Add final year label and version to title
    # theme_bw()
    theme_bw()+
    theme(axis.text = element_text(size = 8),  # Adjust the axis label text size here
          plot.title = element_text(size = 10))  # Adjust the title text size here
  
  return(plot)
}

# Filter your data
df_filtered <- df_all %>%
  filter(Variable %in% c('inc'))

# Define a color palette
colourCount <- length(unique(df_filtered$MAP_Country_Name))
getPalette <- colorRampPalette(brewer.pal(9, "Set1"))(colourCount)

# Create the plots
pdf('Delay/plots/Figure_delay_subregions_Versions.pdf', width = 12, height = 8)

for (subregion in unique(df_filtered$who_subregion)) {
  # Create plots for both versions side by side
  plots <- lapply(c('Over_48hr_delay', 'Over_24hr_delay'), function(version) {
    create_subregion_plot(subregion, df_filtered, getPalette, version)
  })
  
  # Combine the plots side by side
  side_by_side <- grid.arrange(grobs = plots, ncol = 2)
  
  # Print the combined plot
  print(side_by_side)
}

dev.off()


# Create the plots
png('Delay/plots/Figure_delay_subregions_Versions.png', width = 1600, height = 1000, res = 150)  # Adjust dimensions and resolution as needed

plots_list <- list()  # Create an empty list to store individual plots

for (subregion in unique(df_filtered$who_subregion)) {
  # Create plots for both versions side by side
  plots <- lapply(c('Over_48hr_delay', 'Over_24hr_delay'), function(version) {
    create_subregion_plot(subregion, df_filtered, getPalette, version)
  })
  
  # Combine the plots side by side
  side_by_side <- grid.arrange(grobs = plots, ncol = 2)
  
  # Store the combined plot in the list
  plots_list[[subregion]] <- side_by_side
}

# Arrange and save all the plots in a single PNG file
grid.arrange(grobs = plots_list, ncol = 2)  # Arrange all the combined plots

dev.off()

#########################other versions without labels###################################

# Function to create an individual plot for a subregion
create_subregion_plot <- function(subregion, df_filtered, getPalette, version) {
  plot_df <- df_filtered %>%
    filter(who_subregion == subregion, Version == version)
  
  means <- plot_df %>%
    group_by(year) %>%
    summarise(mean_value = mean(preddelay_map))
  
  # Get the label for the final year region mean
  final_year_label <- paste("Mean:", round(means$mean_value[nrow(means)], 2))
  
  # Calculate dynamic x-axis limits
  x_limits <- range(plot_df$year)
  
  plot <- ggplot(plot_df, aes(x = year, y = preddelay_map, color = ISO3)) +
    # geom_line(size = 1, arrow = arrow(length = unit(0.01, 'npc'))) +
    geom_smooth(size = 0.8, se = FALSE, span = 0.4) +
    geom_text_repel(
      data = plot_df %>% filter(year == max(year)),
      aes(label = ISO3),
      segment.size = 0.5,
      nudge_x = 2.0,
      hjust = 1.1
    ) +
    # geom_line(data = means, aes(x = year, y = mean_value), linetype = "dashed", color = "grey35", size = 1.5) +  # Add mean line
    geom_smooth(data = means, aes(x = year, y = mean_value), color = "grey35", size = 2, span=0.4) +  # Add mean line
    scale_colour_manual(values = getPalette, guide = "none") +
    scale_y_continuous(limits = c(0.0, 0.9)) +
    scale_x_continuous(limits = x_limits) +  # Set dynamic x-axis limits
    xlab("Year") +
    ylab("% Malaria Treatment Delay") +
    ggtitle(paste(subregion, final_year_label, version)) +  # Add final year label and version to title
    theme_bw()
  
  return(plot)
}

# Filter your data
df_filtered <- df_all %>%
  filter(Variable %in% c('inc'))

# Define a color palette
colourCount <- length(unique(df_filtered$MAP_Country_Name))
getPalette <- colorRampPalette(brewer.pal(9, "Set1"))(colourCount)

# Create separate PDFs for each version
for (version in c('Over_48hr_delay', 'Over_24hr_delay')) {
  pdf(paste('Delay/plots/Figure_delay_subregions_', version, '.pdf', sep = ''), width = 12, height = 8)

    # Create a list of plots for the second set of code
  plot_list <- lapply(unique(df_filtered$who_subregion), function(subregion) {
    create_subregion_plot(subregion, df_filtered, getPalette, version)
  })
  
  grid.arrange(grobs = plot_list, ncol = 3)
  
  dev.off()
  png(paste('Delay/plots/Figure_delay_subregions_', version, '.png', sep = ''), width = 1600, height = 1000, res = 150)
  # Create a list of plots for the second set of code
  plot_list <- lapply(unique(df_filtered$who_subregion), function(subregion) {
    create_subregion_plot(subregion, df_filtered, getPalette, version)
  })
  
  grid.arrange(grobs = plot_list, ncol = 3)
  
  dev.off()
}

###########################################################
  
  ### PLOTTING delay Usage on a facet
  ### plotting individual countries in facet
for (version in c('Over_48hr_delay', 'Over_24hr_delay')) {
  # pdf(paste('Delay/plots/Figure_delay_all_facet_countries_', version, '.pdf', sep = ''), width = 12, height = 8)
  png(paste('Delay/plots/Figure_delay_all_facet_countries_', version, '.png', sep = ''), width = 1600, height = 1000, res = 150)
  
  # Filter the data by the current version
  df_alternative <-df_filtered %>%
    filter(Version == version)
  
  # Create the plot
  plot <- ggplot(data = df_filtered, aes(x = year, y = preddelay_map)) +
    geom_smooth(colour = "steelblue", se = TRUE, span = 0.4) +
    xlab("Year") +
    ylab("% Malaria Treatment Delay") +
    theme_bw() +
    theme(
      axis.text.x = element_text(angle = 90),
      axis.text = element_text(size = 6),
      strip.background = element_rect(colour = "black", fill = "white"),
      strip.text = element_text(size = 6)
    ) +
    facet_wrap(~ISO3, ncol = 11)
  
  print(plot)
  
  graphics.off()
}


##########combined plot of above
# Filter the data to include only the specified versions
# df_alternative <-df_filtered %>%
#   filter(Version %in% c('Over_48hr_delay', 'Over_24hr_delay'))
# 
# png(paste('Delay/plots/Figure_delay_all_facet_countries_combined_v2.png'), width = 1600, height = 1000, res = 150)
# Create the plot

# plot <- ggplot(data = df_filtered, aes(x = year, y = preddelay_map, color = Version)) +
#   geom_smooth(span = 0.4) +
#   xlab("Year") +
#   ylab("% Malaria Treatment Delay") +
#   theme_bw() +
#   theme(
#     axis.text.x = element_text(angle = 90),
#     axis.text = element_text(size = 7),
#     strip.background = element_rect(colour = "black", fill = "white"),
#     strip.text = element_text(size = 7),
#     legend.position = c(0.6,0.05),  # Position the legend at the bottom
#     legend.box = "horizontal"   # Arrange legend items horizontally
#   ) +
#   facet_wrap(~ISO3, ncol = 11)
# 
# # Adjust legend title and colors
# plot <- plot + scale_color_manual(values = c("Over_48hr_delay" = "steelblue", "Over_24hr_delay" = "orangered"),
#                                   name = "Version")
######################################## EDA and post_modelling work

# load('/mnt/Z/Jailos/new_runx/aug23.comp.RData')
am.data<- inc


p.data0<- am.data

# By country and delay types
p.data2<-p.data0 %>%
  group_by(year, iso3.y) %>%
  summarise(treated = n(),
            act = sum(days_to_antimalarial<=1),
            p_48 = 1 - (act/treated)) %>% 
  mutate(Version = "Over_48hr_delay") %>% 
  dplyr::select(-c(treated, act))

ggplot(data=p.data2 ,aes(x=year,y =p_48)) +
  # geom_bar(stat = "identity",width=0.8,position="stack") + 
  geom_point(stat = "identity", color  = "red") + 
  geom_line(stat = "identity") + 
  facet_wrap(~iso3.y) +
  labs(y="Proportion of prompt AM Fever Treatment", x = "Years", 
       title = "Overall trend - excloutliers+n5\nBy Surveytype", caption = "Nov, GBD 2023")

p.data4<-p.data0 %>%
  group_by(year, iso3.y) %>%
  summarise(treated = n(),
            act = sum(days_to_antimalarial<1),
            p_24 = 1 - (act/treated)) %>% 
  mutate(Version = "Over_24hr_delay") %>% 
  dplyr::select(-c(treated, act))


ggplot(data=p.data4 ,aes(x=year,y =p_24)) +
  geom_point(stat = "identity", color  = "blue") + 
  geom_line(stat = "identity") + 
  facet_wrap(~iso3.y) +
  labs(y="Proportion of prompt AM Fever Treatment", x = "Years", 
       title = "Overall trend - excloutliers+n5\nBy country", caption = "Nov, GBD 2023")


##################now join the datasets anthen plot#############
eda <- df_filtered %>% 
  left_join(p.data2, by = c("ISO3" = "iso3.y", "year", "Version")) %>% 
  left_join(p.data4, by = c("ISO3" = "iso3.y", "year", "Version"))

# df_alternative <-df_filtered %>%
#   filter(Version %in% c('Over_48hr_delay', 'Over_24hr_delay'))
# png(paste('Delay/plots/Figure_delay_all_facet_countries_combined_v2.png'), width = 1600, height = 1000, res = 150)
ggplot(data = eda, aes(x = year, y = preddelay_map, color = Version)) +
  geom_point(aes(x = year, y = p_24), stat = "identity", color = "blue") +
  # geom_line(aes(x = year, y = p_24), stat = "identity", color = "blue")+
  geom_point(aes(x = year, y = p_48), stat = "identity", color = "red") +
  # geom_line(aes(x = year, y = p_48), stat = "identity", color = "red") +
  geom_smooth(span = 0.4) +
  xlab("Year") +
  ylab("% Malaria Treatment Delay") +
  theme_bw() +
  theme(
    axis.text.x = element_text(angle = 90),
    axis.text = element_text(size = 7),
    strip.background = element_rect(colour = "black", fill = "white"),
    strip.text = element_text(size = 7),
    legend.position = c(0.6,0.05),  # Position the legend at the bottom
    legend.box = "horizontal"   # Arrange legend items horizontally
  ) +
  facet_wrap(~ISO3, ncol = 11)+
  scale_color_manual(values = c("Over_48hr_delay" = "steelblue", "Over_24hr_delay" = "orangered"),
                     name = "Version")
ggsave(paste('Delay/plots/Figure_delay_all_facet_countries_combined_v3.png'), width = 1600, height = 1000, res = 150)

# print(plot)

# dev.off()

##############

  # Weighted Delay metric and plot ####
  ## get incidence and treatment seeking rate, to weight by cases
  inc <- read.csv('/mnt/Z/GBD2020/Processing/Stages/09c_Combine_Surveillance_and_Cartographic_Draw_Tables/Checkpoint_Outputs/Pf+Pv_incidence_mean.csv')
  #inc <- read.csv('/mnt/Z/GBD2022/Processing/Stages/27_Combine_Surveillance_and_Cartographic_Tables/Checkpoint_Outputs/20221012/adjusted_covid_v6/Pf+Pv_incidence_mean.csv')
  
  # Check if exclude any countries
  #inc <- inc %>% filter(!country_name == "India") # Plotted for Supplimentary materials
  
  ## want to know Delay usage rate out of those that sought treatment
  ts_ts <- read.csv('/home/srumisha/antimalarials/12.3_Treatmentseeking/Code/trtseek.table.forrasters.csv') %>%
  # ts_ts <- read.csv('/mnt/Z/GBD2023/Processing/Stages/04_Model_Treatment_Seeking/Checkpoint_Outputs/20231108 - BEST/TS_predictions_GAMkNN.csv') %>% filter(Admin_Unit_Level== "ADMIN0") %>% janitor::clean_names() %>%
    dplyr::select(c(location_name, year, trtseek))
    # dplyr::select(c(location_name=admin_unit_name, year, trtseek = any_pred_low))
  
  names(ts_ts)[1] <- "MAP_Country_Name"
  
  ts_ts <- df_all %>% left_join(ts_ts)#, by = c("MAP_Country_Name")
  
  sum(is.na(ts_ts$ISO3)) # should be zero
  missing <- ts_ts[is.na(ts_ts$ISO3), ]
  missing <- ts_ts[is.na(ts_ts$trtseek), ]
  
  ## want to join these three file onto the main file
  head(inc)
  
  inc_sub <- inc %>% filter(ihme_age_group_id == "All_Ages")
  names(inc_sub)[2] <- "ISO3"
  
  df_all_inc_ts <-  ts_ts %>%
    left_join((inc_sub %>% filter(admin_unit_level=="ADMIN0")), by = c('ISO3', 'year')) %>% filter(Version=="Over_24hr_delay", Variable=='inc')
    # left_join((inc_sub %>% filter(admin_unit_level=="ADMIN0")), by = c('ISO3', 'year')) %>% filter(Variable=='inc')
  
  ## can't do another straight left join
  ## we don't have ts values for zanzibar so give it the tanzania ts rate, change the iso code after this join
  ####???df_all_inc$ISO3[df_all_inc$MAP_Country_Name == "Zanzibar" ] <- "TZA"
  
  # df_all_inc_ts <- df_all_inc %>%
  #   left_join(ts_ts)
  # 
  missing <- df_all_inc_ts[is.na(df_all_inc_ts$trtseek), ]
  
  ## summarise regional plots, we want global, SSA and Non SSA.
  #df <- df %>% dplyr::select(-c(uid, admin_level))
  #names(df)[5] <- "who_subregion"
  # names(df_all_inc_ts)[3] <- "MAP_Country_Name"
  
  # First global, make counts then summarise to region, in this case region = global
  
  # df_global_summary <- df_all %>%
  #   group_by(year, MAP_Country_Name, ISO3) %>%
  #   mutate(am_delay_count = eft3 * population) %>%
  #   ungroup()
  #   
  # df_global_summary <- df_global_summary %>%
  #   group_by(year) %>%
  #   summarise(am_delay_count = sum(am_delay_count, na.rm = TRUE),
  #             pop = sum(population, na.rm = TRUE)) %>%
  #   mutate(region = "Global",
  #          eft3_pop_weighted = am_delay_count/pop) %>%
  #   ungroup()

  ###################################################
  
  #filter out one by one
  #Version Variable
  
 df_global_summary <- df_all_inc_ts %>%
    group_by(year, MAP_Country_Name, ISO3) %>%
    mutate(case_count = mean_incidence_rate * population,
           trt_seek_count = case_count * trtseek,
           am_delay_count = trt_seek_count * preddelay_map) %>%
    ungroup()
  ###################################################
  ##all versions and variables
  # df_global_summary <- df_all_inc_ts %>%
  #   group_by(year, MAP_Country_Name, ISO3) %>%
  #   mutate(case_count = mean_incidence_rate * population,
  #          trt_seek_count = case_count * trtseek,
  #          am_delay_count = trt_seek_count * preddelay_map) %>%
  #   ungroup()
  
  df_global_summary <- df_global_summary %>%
    group_by(year) %>%
    summarise(am_delay_count = sum(am_delay_count, na.rm = TRUE),
              trt_seek_sum = sum(trt_seek_count, na.rm = TRUE),
              pop = sum(population, na.rm = TRUE)) %>%
    mutate(region = "All Africa",
           am_pop_weighted = am_delay_count/trt_seek_sum) %>%
    ungroup()
  
  
  # calc counts
  df_region_summary <- df_all_inc_ts %>%
    # filter(MAP_Country_Name = "Malawi") %>% 
    group_by(year, MAP_Country_Name, ISO3) %>%
    mutate(case_count = mean_incidence_rate * population,
           trt_seek_count = case_count * trtseek,
           am_delay_count = trt_seek_count * preddelay_map) %>%
    ungroup()
  
  # summarise
  df_region_summary <- df_region_summary %>%  
    group_by(year, who_subregion) %>%
    summarise(am_delay_count = sum(am_delay_count, na.rm = TRUE),
              trt_seek_sum = sum(trt_seek_count, na.rm = TRUE),
              pop = sum(population, na.rm = TRUE)) %>%
    mutate(#eft_pop = am_delay_count / pop,
      am_pop_weighted = am_delay_count/trt_seek_sum) %>%
    ungroup()
  
  df_ssa <- subset(df_all_inc_ts, who_subregion %in% c("AFRO-E", "AFRO-C", "AFRO-S", "AFRO-W"))
  df_non_ssa <- subset(df_all_inc_ts, who_subregion %in% c("EMRO"))
  
  # calc counts
  df_ssa_regions <- df_ssa %>%
    group_by(year, MAP_Country_Name, ISO3) %>%
    mutate(case_count = mean_incidence_rate * population,
           trt_seek_count = case_count * trtseek,
           am_delay_count = trt_seek_count * preddelay_map) %>%
    ungroup()
  
  # summarise
  df_ssa_regions <- df_ssa_regions %>%  
    group_by(year, who_subregion) %>%
    summarise(am_delay_count = sum(am_delay_count, na.rm = TRUE),
              trt_seek_sum = sum(trt_seek_count, na.rm = TRUE),
              pop = sum(population, na.rm = TRUE)) %>%
    mutate(region = "WHO AFRO",
           am_pop_weighted = am_delay_count/trt_seek_sum) %>%
    ungroup()
  
  # calc counts
  df_non_ssa_regions <- df_non_ssa %>%
    group_by(year, MAP_Country_Name, ISO3) %>%
    mutate(case_count = mean_incidence_rate * population,
           trt_seek_count = case_count * trtseek,
           am_delay_count = trt_seek_count * preddelay_map) %>%
    ungroup() 
  
  df_non_ssa_regions <- df_non_ssa_regions %>%
    group_by(year, who_subregion) %>%
    summarise(am_delay_count = sum(am_delay_count, na.rm = TRUE),
              trt_seek_sum = sum(trt_seek_count, na.rm = TRUE),
              pop = sum(population, na.rm = TRUE)) %>%
    mutate(region = "nonAFRO",
           am_pop_weighted = am_delay_count/trt_seek_sum) %>%
    ungroup()
  
  
  # calc counts
  df_ssa_summary <- df_ssa %>%
    group_by(year, MAP_Country_Name, ISO3) %>%
    mutate(case_count = mean_incidence_rate * population,
           trt_seek_count = case_count * trtseek,
           am_delay_count = trt_seek_count * preddelay_map) %>%
    ungroup()   
  
  df_ssa_summary <- df_ssa_summary %>%
    group_by(year) %>%
    summarise(am_delay_count = sum(am_delay_count, na.rm = TRUE),
              trt_seek_sum = sum(trt_seek_count, na.rm = TRUE),
              pop = sum(population, na.rm = TRUE)) %>%
    mutate(region = "WHO AFRO",
             am_pop_weighted = am_delay_count/trt_seek_sum) %>%
    ungroup()
  
  
  # calc counts
  df_non_ssa_summary <- df_non_ssa %>%
    group_by(year, MAP_Country_Name, ISO3) %>%
    mutate(case_count = mean_incidence_rate * population,
           trt_seek_count = case_count * trtseek,
           am_delay_count = trt_seek_count * preddelay_map) %>%
    ungroup() 
  
  df_non_ssa_summary <- df_non_ssa_summary %>%  
    group_by(year) %>%
    summarise(am_delay_count = sum(am_delay_count, na.rm = TRUE),
              trt_seek_sum = sum(trt_seek_count, na.rm = TRUE),
              pop = sum(population, na.rm = TRUE)) %>%
    mutate(region = "nonAFRO",
           #eft_pop = am_delay_count / pop,
           am_pop_weighted = am_delay_count/trt_seek_sum) %>%
    ungroup()
  
  
  ### combine the regions
  df_regional_summary <- rbind(df_global_summary, df_ssa_summary, df_non_ssa_summary)
  
  ## combine ssa and non ssa
  df_small_summary <- rbind(df_ssa_regions, df_non_ssa_regions)
  
  ## add global for ssa and non ssa facet plots and add regional summary
  ## need to add a who_subregion column to be able to combine these.
  df_global_ssa <- df_global_summary
  df_global_ssa$who_subregion <- "All Africa"
  df_global_ssa$region <- "WHO AFRO"
  
  df_ssa_summary2 <- df_ssa_summary
  df_ssa_summary2$who_subregion <- "WHO AFRO"
  
  df_global_non_ssa <- df_global_summary
  df_global_non_ssa$who_subregion <- "All Africa"
  df_global_non_ssa$region <- "nonAFRO"
  
  df_non_ssa_summary2 <- df_non_ssa_summary
  df_non_ssa_summary2$who_subregion <- "nonAFRO"
  
  ### re order regional dfs 
  df_ssa_regions2 <- df_ssa_regions[,c(1,3,4,5,6,7,2)]
  df_non_ssa_regions2 <- df_non_ssa_regions[,c(1,3,4,5,6,7,2)]
  
  df_ssa_regions2 <- as.data.frame(df_ssa_regions2)
  df_non_ssa_regions2 <- as.data.frame(df_non_ssa_regions2)
  df_global_ssa <- as.data.frame(df_global_ssa)
  df_global_non_ssa <- as.data.frame(df_global_non_ssa)
  df_ssa_summary2 <- as.data.frame(df_ssa_summary2)
  df_non_ssa_summary2 <- as.data.frame(df_non_ssa_summary2)
  
  df_small_summary2 <- rbind(df_global_ssa, #df_global_non_ssa,
                             df_ssa_summary2, df_non_ssa_summary2,
                             df_ssa_regions)#, df_non_ssa_regions2)
  
  
  region.labs <- c("Outside WHO AFRO", "Within WHO AFRO")
  # region.labs <- c("EMRO", "WHO AFRO")
  names(region.labs) <- c("nonAFRO", "WHO AFRO")
  
  df_small_summary2$who_subregion <- factor(df_small_summary2$who_subregion,
                                            levels = c("All Africa", "nonAFRO", "WHO AFRO",
                                                       "AFRO-C", "AFRO-E", "AFRO-S", "AFRO-W"))
  
  #### plot makes line graphs displaying who subregions and aggregated global, ssa, non ssa lines.
  # colour scheme taken from ColorBrewer dark 2 palette.
  plot.regional <- ggplot() +
    geom_smooth(data = df_small_summary2, aes(x = year, y = am_pop_weighted, colour = who_subregion, fill = who_subregion)) +
    geom_text_repel(data = df_small_summary2 %>% filter(year == last(year)), aes(label = who_subregion,
                                                                                 x = year,
                                                                                 y = am_pop_weighted,
                                                                                 color = who_subregion),
                    size = 4,
                    segment.colour = "black",
                    segment.alpha = 0.5,
                    segment.size = 0.2,
                    nudge_x = 3.5,
                    direction = "y",
                    arrow = arrow(length = unit(0.01, 'npc'))) +
    # labs(x = "Year", y = "% Malaria Treatment Delay", title = paste("Population-weighted Treatment Delay among",Variable),
    labs(x = "Year", y = "Proportion Delay", title = "Population-weighted Treatment Delay of Over 24hrs",
         caption = "All Africa (AFRO + Africa-EMRO); AFRO-W (Western Africa); AFRO-E (Eastern Africa); \nAFRO-S (Southern Africa); AFRO-C (Central Africa);EMRO (Eastern Mediterranean Region)") +
    coord_cartesian(ylim = c(0.15, 0.8)) +
    scale_y_continuous(limits = c(0.15, 0.8)) +
    scale_colour_manual("who_subregion", breaks = c("All Africa", "nonAFRO", "WHO AFRO", "AFRO-EMRO",
                                                    "AFRO-C", "AFRO-E", "AFRO-S", "AFRO-W"),
                        values = c("#e31a1c", "#a6cee3", "#6a3d9a", "#cab2d6",
                                            "#ff7f00", "#b2df8a", "#fb9a99", "#1f78b4"),
                                            guide = FALSE) +
    theme_bw() +
    theme(plot.caption = element_text(hjust = 0), title = element_text(hjust = 0.5),
          axis.title.y = element_text(margin = margin(r = 15)), axis.text = element_text(size = 10), strip.text = element_text(size = 8), # Add margin to Y-axis title
          legend.position = "none")  # Remove the legend
  
  plot.regional
  
#############All Africa only
  #### plot makes line graphs displaying who subregions and aggregated global, ssa, non ssa lines.
  # colour scheme taken from ColorBrewer dark 2 palette.
  plot.continental <- ggplot() +
    geom_smooth(data = filter(df_small_summary2, who_subregion=='All Africa'), aes(x = year, y = am_pop_weighted, colour = who_subregion, fill = who_subregion)) +
    # geom_text_repel(data = filter(df_small_summary2, who_subregion=='All Africa') %>% filter(year == last(year)), aes(label = who_subregion,
    #                                                                              x = year,
    #                                                                              y = am_pop_weighted,
    #                                                                              color = who_subregion),
                    #size = 4
                    # segment.colour = "black",
                    # segment.alpha = 0.5
                    # segment.size = 0.2,
                    # nudge_x = 3.5,
                    # direction = "y",
                    # arrow = arrow(length = unit(0.01, 'npc')
                                  #) +
    # labs(x = "Year", y = "% Malaria Treatment Delay", title = paste("Population-weighted Treatment Delay among",Variable),
    labs(x = "Year", y = "Proportion Delay", title = "Population-weighted Treatment Delay >24hrs",
         caption = "All Africa (AFRO + Africa-EMRO") +
    coord_cartesian(ylim = c(0.15, 0.8)) +
    scale_y_continuous(limits = c(0.15, 0.8), labels = scales::percent_format(), n.breaks = 4) +
    scale_colour_manual("who_subregion", breaks = c("All Africa"),
                        values = c("#e31a1c"), guide = FALSE) +
    theme_bw() +
    theme(plot.caption = element_text(hjust = 0), title = element_text(hjust = 0.5),
          axis.title.y = element_text(margin = margin(r = 15)), axis.text = element_text(size = 12), strip.text = element_text(size = 8), # Add margin to Y-axis title
          legend.position = "none")  # Remove the legend
    plot.continental
    ggsave('/mnt/Z/Jailos/new_runx/Delay/Delay/plots/Continent-trend.png',width = 12, height = 8, dpi = 300)
    
  