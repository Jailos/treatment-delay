# # Recreating AM maps
# # Outputs are: /mnt/Z/GBD2022/Processing/Stages/12_AM_Coverage_Global/12.2_Proportionalusage/Checkpoint_Outputs/maps
# library(png)
# library(tmap)
# library(raster)
# library(tmaptools)
# library(sf)
# library(foreach)
# library(doParallel)
# 
# # Set the folder paths
# folder_path_delay <- paste0(output.dir, output.folder, '/rasters/', date.folder, '/')
# folder_path_limits <- "/mnt/Z/GBD2020/Processing/Stages/04d_Create_PostHoc_Masks/Checkpoint_Outputs/Pf/"
# 
# # Get a list of file names in the folders
# file_names_delay <- list.files(folder_path_delay, pattern = ".tif$", full.names = TRUE)
# file_names_limits <- paste0(folder_path_limits, "Pf_PostHoc_ZeroAPIForcing_Limits_1995_5k.tif")
# 
# # Read in the limit raster
# raster_list_limits <- lapply(file_names_limits, raster)
# 
# # Set up parallel backend
# cores <- 20 # Number of CPU cores to utilize
# cl <- makeCluster(cores)
# registerDoParallel(cl)
# 
# # Function to create and save map images
# create_map_png_parallel <- function(file_names, output_folder, folder_path_limits) {
#   foreach(file = file_names, .packages = c("raster", "tmap", "sf", "tmaptools")) %dopar% {
#     # Read in the raster
#     ras <- raster(file)
#     
#     # Convert the raster values to percentages
#     ras <- ras * 100
#     
#     # Extract the year from the file name
#     year <- substr(basename(file), start = nchar(basename(file)) - 7, stop = nchar(basename(file)) - 4)
#     
#     # Get the corresponding limit raster for the year
#     limit_file <- paste0(folder_path_limits, "Pf_PostHoc_ZeroAPIForcing_Limits_1995_5k.tif")
#     limit <- raster(limit_file)
#     
#     # Get the polygon data
#     data("World")
#     
#     # Set up the map
#     map <- tm_shape(World$continent=="Africa") +
#       tm_fill("#b1d5e9") +  # Background color
#       tm_borders("black", lwd = 0.2, alpha = 0.8) +  # Borders of countries
#       tm_shape(ras, raster.downsample = FALSE) +
#       tm_raster(title = paste("Malaria Treatment Delay", year),
#                 style = "cont",
#                 palette = "RdPu",
#                 breaks = c(10, 30, 50, 70),
#                 legend.is.portrait = FALSE,
#                 legend.format = list(fun = function(x) paste0(formatC(x, digits = 0, format = "f"), "%"))) +
#       tm_shape(limit, raster.downsample = FALSE) +
#       tm_raster(style = "cat",
#                 palette = c("#C1CDCD", "#00000000"),
#                 legend.show = FALSE) +
#       tm_shape(World) +
#       tm_borders("black", lwd = 0.2, alpha = 0.8) +
#       tm_logo("/mnt/Z/logos/MAP logo/01. PNG/TKI MAP_REVISED LOGO_MASTER.png", height = 1.1, 
#               position = c(0.615, 0.27)) +
#       tm_layout(bg.color = "#0077be",
#                 frame = "white",
#                 legend.bg.color = "white",
#                 legend.bg.alpha = 0.4,
#                 attr.outside = TRUE,
#                 legend.outside = TRUE)
#     
#     # Save the plot as a PNG file
#     png_file <- file.path(output_folder, paste0(basename(file), ".png"))
#     tmap_save(map, filename = png_file, width = 8, height = 3.1, units = "in", dpi = 300)
#   }
# }
# 
# # Set the output folder
# output_folder_delay <- paste0(output.dir, output.folder, '/rasters/', date.folder, '/Maps/')
# dir.create(output_folder_delay, showWarnings = FALSE, recursive = TRUE)
# 
# # Call the function for the delay files in parallel
# create_map_png_parallel(file_names_delay, output_folder_delay, folder_path_limits)
# 
# # Stop the parallel cluster
# stopCluster(cl)


# # Recreating AM maps
# # Outputs are: /mnt/Z/GBD2022/Processing/Stages/12_AM_Coverage_Global/12.2_Proportionalusage/Checkpoint_Outputs/maps
# library(png)
# library(tmap)
# library(raster)
# library(tmaptools)
# library(sf)
# library(foreach)
# library(doParallel)
# 
# # Set the folder paths
# folder_path_delay <- paste0(output.dir, output.folder, '/rasters/', date.folder, '/')
# folder_path_limits <- "/mnt/Z/GBD2020/Processing/Stages/04d_Create_PostHoc_Masks/Checkpoint_Outputs/Pf/"
# 
# # Get a list of file names in the folders
# file_names_delay <- list.files(folder_path_delay, pattern = ".tif$", full.names = TRUE)
# file_names_limits <- paste0(folder_path_limits, "Pf_PostHoc_ZeroAPIForcing_Limits_1995_5k.tif")
# 
# # Read in the limit raster
# raster_list_limits <- lapply(file_names_limits, raster)
# 
# # Load world data
# data(World)
# 
# # Filter World to include only African countries
# africa <- World[World$continent == "Africa", ]
# 
# # Function to crop raster to Africa
# crop_to_africa <- function(raster, africa) {
#   return(mask(crop(raster, extent(africa)), africa))
# }
# 
# # Set up parallel backend
# cores <- 20 # Number of CPU cores to utilize
# cl <- makeCluster(cores)
# registerDoParallel(cl)
# 
# # Function to create and save map images
# create_map_png_parallel <- function(file_names, output_folder, folder_path_limits) {
#   foreach(file = file_names, .packages = c("raster", "tmap", "sf", "tmaptools")) %dopar% {
#     # Read in the raster
#     ras <- raster(file)
#     
#     # Convert the raster values to percentages
#     ras <- ras * 100
#     
#     # Crop the raster to Africa
#     ras <- crop_to_africa(ras, africa)
#     
#     # Extract the year from the file name
#     year <- substr(basename(file), start = nchar(basename(file)) - 7, stop = nchar(basename(file)) - 4)
#     
#     # Get the corresponding limit raster for the year and crop it to Africa
#     limit_file <- paste0(folder_path_limits, "Pf_PostHoc_ZeroAPIForcing_Limits_1995_5k.tif")
#     limit <- raster(limit_file)
#     limit <- crop_to_africa(limit, africa)
#     
#     # Set up the map
#     map <- tm_shape(africa) +
#       tm_fill("#b1d5e9") +  # Background color
#       tm_borders("black", lwd = 0.2, alpha = 0.8) +  # Borders of countries
#       tm_shape(ras, raster.downsample = FALSE) +
#       tm_raster(title = paste("Malaria Treatment Delay", year),
#                 style = "cont",
#                 palette = "RdPu",
#                 # breaks = c(10, 30, 50, 70),
#                 breaks = c(0, 10, 20, 30, 40, 50, 70,80, 90,100),
#                 legend.is.portrait = FALSE,
#                 legend.format = list(fun = function(x) paste0(formatC(x, digits = 0, format = "f"), "%"))) +
#       tm_shape(limit, raster.downsample = FALSE) +
#       tm_raster(style = "cat",
#                 palette = c("#C1CDCD", "#00000000"),
#                 legend.show = FALSE) +
#       tm_shape(africa) +
#       tm_borders("black", lwd = 0.2, alpha = 0.8) +
#       # tm_logo("/mnt/Z/logos/MAP logo/01. PNG/TKI MAP_REVISED LOGO_MASTER.png", height = 1.1, 
#       #         position = c(0.615, 0.27)) +
#       # tm_layout(bg.color = "#0077be",
#       tm_layout(bg.color = "#b1d5e9",
#                 frame = "white",
#                 legend.bg.color = "white",
#                 legend.bg.alpha = 0.4,
#                 attr.outside = TRUE,
#                 legend.outside = FALSE)
#     
#     # Save the plot as a PNG file
#     png_file <- file.path(output_folder, paste0(basename(file), ".png"))
#     tmap_save(map, filename = png_file, width = 8, height = 3.1, units = "in", dpi = 300)
#   }
# }
# 
# # Set the output folder
# output_folder_delay <- paste0(output.dir, output.folder, '/rasters/', date.folder, '/Maps/')
# dir.create(output_folder_delay, showWarnings = FALSE, recursive = TRUE)
# 
# # Export the necessary objects to the worker nodes
# clusterExport(cl, c("crop_to_africa", "africa"))
# 
# # Call the function for the delay files in parallel
# create_map_png_parallel(file_names_delay, output_folder_delay, folder_path_limits)
# 
# # Stop the parallel cluster
# stopCluster(cl)
# 
# # 
# 
# #####white backgound
# # Recreating AM maps
# # Outputs are: /mnt/Z/GBD2022/Processing/Stages/12_AM_Coverage_Global/12.2_Proportionalusage/Checkpoint_Outputs/maps
# library(png)
# library(tmap)
# library(raster)
# library(tmaptools)
# library(sf)
# library(foreach)
# library(doParallel)
# 
# # Set the folder paths
# folder_path_delay <- paste0(output.dir, output.folder, '/rasters/', date.folder, '/')
# folder_path_limits <- "/mnt/Z/GBD2020/Processing/Stages/04d_Create_PostHoc_Masks/Checkpoint_Outputs/Pf/"
# 
# # Get a list of file names in the folders
# file_names_delay <- list.files(folder_path_delay, pattern = ".tif$", full.names = TRUE)
# file_names_limits <- paste0(folder_path_limits, "Pf_PostHoc_ZeroAPIForcing_Limits_1995_5k.tif")
# 
# # Read in the limit raster
# raster_list_limits <- lapply(file_names_limits, raster)
# 
# # Load world data
# data(World)
# 
# # Filter World to include only African countries
# africa <- World[World$continent == "Africa", ]
# 
# # Function to crop raster to Africa
# crop_to_africa <- function(raster, africa) {
#   return(mask(crop(raster, extent(africa)), africa))
# }
# 
# # Set up parallel backend
# cores <- 20 # Number of CPU cores to utilize
# cl <- makeCluster(cores)
# registerDoParallel(cl)
# 
# # Function to create and save map images
# create_map_png_parallel <- function(file_names, output_folder, folder_path_limits) {
#   foreach(file = file_names, .packages = c("raster", "tmap", "sf", "tmaptools")) %dopar% {
#     # Read in the raster
#     ras <- raster(file)
#     
#     # Convert the raster values to percentages
#     ras <- ras * 100
#     
#     # Crop the raster to Africa
#     ras <- crop_to_africa(ras, africa)
#     
#     # Extract the year from the file name
#     year <- substr(basename(file), start = nchar(basename(file)) - 7, stop = nchar(basename(file)) - 4)
#     
#     # Get the corresponding limit raster for the year and crop it to Africa
#     limit_file <- paste0(folder_path_limits, "Pf_PostHoc_ZeroAPIForcing_Limits_1995_5k.tif")
#     limit <- raster(limit_file)
#     limit <- crop_to_africa(limit, africa)
#     
#     # Set up the map
#     map <- tm_shape(africa) +
#       tm_fill("#ffffff") +  # Background color set to white
#       tm_borders("black", lwd = 0.2, alpha = 0.8) +  # Borders of countries
#       tm_shape(ras, raster.downsample = FALSE) +
#       tm_raster(title = paste("Malaria Treatment Delay", year),
#                 style = "cont",
#                 palette = "RdPu",
#                 breaks = c(0, 10, 20, 30, 40, 50, 70, 80, 90, 100),
#                 legend.is.portrait = FALSE,
#                 legend.format = list(fun = function(x) paste0(formatC(x, digits = 0, format = "f"), "%"))) +
#       tm_shape(limit, raster.downsample = FALSE) +
#       tm_raster(style = "cat",
#                 palette = c("#ffffff", "#00000000"),  # Set no data color to white
#                 legend.show = FALSE) +
#       tm_shape(africa) +
#       tm_borders("black", lwd = 0.2, alpha = 0.8) +
#       tm_layout(bg.color = "#ffffff",  # Background color of the map
#                 frame = "white",
#                 legend.bg.color = "transparent",  # Remove the band around the legend
#                 legend.bg.alpha = 0,
#                 attr.outside = TRUE,
#                 legend.outside = FALSE)
#     
#     # Save the plot as a PNG file
#     png_file <- file.path(output_folder, paste0(basename(file), ".png"))
#     tmap_save(map, filename = png_file, width = 8, height = 3.1, units = "in", dpi = 300)
#   }
# }
# 
# # Set the output folder
# output_folder_delay <- paste0(output.dir, output.folder, '/rasters/', date.folder, '/Maps/')
# dir.create(output_folder_delay, showWarnings = FALSE, recursive = TRUE)
# 
# # Export the necessary objects to the worker nodes
# clusterExport(cl, c("crop_to_africa", "africa"))
# 
# # Call the function for the delay files in parallel
# create_map_png_parallel(file_names_delay, output_folder_delay, folder_path_limits)
# 
# # Stop the parallel cluster
# stopCluster(cl)
# 


#####Final worked
# Recreating AM maps
# Outputs are: /mnt/Z/GBD2022/Processing/Stages/12_AM_Coverage_Global/12.2_Proportionalusage/Checkpoint_Outputs/maps
library(png)
library(tmap)
library(raster)
library(tmaptools)
library(sf)
library(foreach)
library(doParallel)

# Set the folder paths
folder_path_delay <- paste0(output.dir, output.folder, '/rasters/', date.folder, '/')
folder_path_limits <- "/mnt/Z/GBD2020/Processing/Stages/04d_Create_PostHoc_Masks/Checkpoint_Outputs/Pv/"

# Get a list of file names in the folders
file_names_delay <- list.files(folder_path_delay, pattern = ".tif$", full.names = TRUE)
file_names_limits <- paste0(folder_path_limits, "Pv_PostHoc_ZeroAPIForcing_Limits_1995_5k.tif")

# Read in the limit raster
raster_list_limits <- lapply(file_names_limits, raster)

# Load world data
data(World)

# Filter World to include only African countries
africa <- World[World$continent == "Africa", ]

# Function to crop raster to Africa
crop_to_africa <- function(raster, africa) {
  return(mask(crop(raster, extent(africa)), africa))
}

# Set up parallel backend
cores <- 20 # Number of CPU cores to utilize
cl <- makeCluster(cores)
registerDoParallel(cl)

# Function to create and save map images
create_map_png_parallel <- function(file_names, output_folder, folder_path_limits) {
  foreach(file = file_names, .packages = c("raster", "tmap", "sf", "tmaptools")) %dopar% {
    # Read in the raster
    ras <- raster(file)
    
    # Convert the raster values to percentages
    ras <- ras * 100
    
    # Crop the raster to Africa
    ras <- crop_to_africa(ras, africa)
    
    # # Calculate the breaks dynamically based on the range of raster values
    # min_val <- minValue(ras)
    # max_val <- maxValue(ras)
    # breaks <- seq(min_val, max_val, length.out = 6)  # Adjust the number of breaks as needed
    # 
    
    # Extract the year from the file name
    year <- substr(basename(file), start = nchar(basename(file)) - 7, stop = nchar(basename(file)) - 4)
    
    # Get the corresponding limit raster for the year and crop it to Africa
    limit_file <- paste0(folder_path_limits, "Pv_PostHoc_ZeroAPIForcing_Limits_1995_5k.tif")
    limit <- raster(limit_file)
    limit <- crop_to_africa(limit, africa)
    
    # Set up the map
    map <- tm_shape(africa) +
      tm_fill("#b1d5e9") +  # Background color for the sea
      tm_borders("black", lwd = 0.2, alpha = 0.8) +  # Borders of countries
      tm_shape(ras, raster.downsample = FALSE) +
      tm_raster(title = paste("Fraction of treatments delayed \nby >24hrs in", year),
                
                style = "cont",
                palette = "RdPu",
                # palette = c("yellow", "purple"),  # 2-color ramp from yellow to purple
                # breaks = c(0, 10, 20, 30, 40, 50, 70, 80, 90, 100),
                breaks = c(0, 20, 40, 60, 80, 100),
                # breaks = breaks,
                legend.is.portrait = FALSE,
                legend.format = list(fun = function(x) paste0(formatC(x, digits = 0, format = "f"), "%"))) +
      tm_shape(limit, raster.downsample = FALSE) +
      tm_raster(style = "cat",
                palette = c("#ffffff", "#00000000"),  # Set no data color to white
                legend.show = FALSE) +
      tm_shape(africa) +
      tm_borders("black", lwd = 0.2, alpha = 0.8) +
      tm_layout(bg.color = "#b1d5e9",  # Background color for the sea
                frame = "white",
                legend.bg.color = "transparent",  # Remove the band around the legend
                legend.bg.alpha = 0,
                attr.outside = TRUE,
                legend.outside = FALSE)
    
    # Save the plot as a PNG file
    png_file <- file.path(output_folder, paste0(basename(file), ".png"))
    pdf_file <- file.path(output_folder, paste0(basename(file), ".pdf"))
    # tmap_save(map, filename = png_file, width = 8, height = 3.1, units = "in", dpi = 300)
    tmap_save(map, filename = png_file, width = 3.8, height = 4, units = "in", dpi = 300)
    tmap_save(map, filename = pdf_file, width = 3.8, height = 4, units = "in", dpi = 300)
  }
}

# Set the output folder
output_folder_delay <- paste0(output.dir, output.folder, '/rasters/', date.folder, '/Maps/')
dir.create(output_folder_delay, showWarnings = FALSE, recursive = TRUE)

# Export the necessary objects to the worker nodes
clusterExport(cl, c("crop_to_africa", "africa"))

# Call the function for the delay files in parallel
create_map_png_parallel(file_names_delay, output_folder_delay, folder_path_limits)

# Stop the parallel cluster
stopCluster(cl)
