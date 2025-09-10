library(raster)
library(dplyr)
library(ggplot2)
library(sf)

# Output folder definition
# output.folder <- 'high_quintile_v2'

# Define the input filenames
admin.raster.filename <- '/mnt/Z/master_geometries/Admin_Units/Global/MAP/2018/MG_5K/Rasters/admin2018_0_MG_5K.tif'
proportional.table.filename <- paste0(output.dir, output.folder, '/', output.folder, '_predicted_delaytreat_forrasters_bym_relax_CIs.csv')
template_path <- '/mnt/Z/GBD2022/Processing/Stages/23_Cartographic_PfPR_Cube/Checkpoint_Outputs/20220902/realizations_adjusted_covid_v3/REALISATIONS.GBD2022.2020.1.PR.tif'

# Define the years
start.year <- 2006
end.year <- 2022
year.list <- start.year:end.year
n.years <- end.year - start.year + 1

# Read in raster
template <- raster(template_path)
admin <- raster(admin.raster.filename) %>% raster::crop(template) %>% raster::mask(template)

plot(admin)
dim(admin)
# Get the unique values in the raster (these will be the country codes)
admin.list <- unique(admin)

# Read in the proportional table
proportional.table <- read.csv(proportional.table.filename) %>%
  filter(location_name != 'Zanzibar')

# Get the number of countries in the proportional table
country.list <- unique(proportional.table$uid)

# Collate the list to only include ID values in BOTH your table and the admin raster
index <- country.list %in% admin.list 
country.list <- country.list[index]

n.countries <- length(country.list) # This will be the loop counter

# Define the output paths for the Prop rasters
delay.path <- paste0(output.dir, output.folder, '/rasters/', date.folder, '/')
dir.create(delay.path, showWarnings = FALSE, recursive = TRUE)

# List of columns to iterate over
columns <- c("preddelay_map", "mean_value", "upper_ci", "lower_ci")

for (column in columns) {
  for (y in year.list) {
    year.val = y
    
    # Set the new (single-year, will be replaced on next loop iteration) raster for holding the proportional values (initially set to all zeros)
    proportional.raster <- admin * 0
    
    # Loop through all countries to populate the temp.proportional.raster for this year - this is the slow part (1 to 2 minutes)
    for (c in 1:n.countries) {
      # Get the country id value
      id.val <- country.list[c]
      # Pull the proportion from the table for the specific country and year
      proportional.row <- proportional.table[proportional.table$uid == id.val & proportional.table$year == year.val,]
      proportional.value <- proportional.row[[column]]
      
      # Create a temp global raster where the pixels for the country have the value 1 and all other pixels have the value zero
      temp.raster <- match(admin, id.val, nomatch = 0)
      temp.raster <- temp.raster * proportional.value
      
      # Add the temp raster to the running total raster, thereby placing the proportional value into the raster for each country
      proportional.raster <- proportional.raster + temp.raster
    }
    
    # Write out the raster for the current column and year
    writeRaster(proportional.raster,
                filename = paste0(delay.path, 'delaytreat_', column, '.', y, '.tif'),
                format = 'GTiff', overwrite = TRUE, options = c('COMPRESS' = 'LZW'))
    print(paste(year.val, column))
  }
}

# Quick check
par(mfrow = c(2, 2))
plot(raster(paste0(delay.path, 'delaytreat_preddelay_map.2006.tif')), main = 'Preddelay Map 2006')
plot(raster(paste0(delay.path, 'delaytreat_preddelay_map.2010.tif')), main = 'Preddelay Map 2010')
plot(raster(paste0(delay.path, 'delaytreat_preddelay_map.2015.tif')), main = 'Preddelay Map 2015')
plot(raster(paste0(delay.path, 'delaytreat_preddelay_map.2020.tif')), main = 'Preddelay Map 2020')
plot(raster(paste0(delay.path, 'delaytreat_preddelay_map.2022.tif')), main = 'Preddelay Map 2022')
plot(raster(paste0(delay.path, 'delaytreat_mean_value.2006.tif')), main = 'Mean Value 2006')
plot(raster(paste0(delay.path, 'delaytreat_mean_value.2010.tif')), main = 'Mean Value 2010')
plot(raster(paste0(delay.path, 'delaytreat_mean_value.2015.tif')), main = 'Mean Value 2015')
plot(raster(paste0(delay.path, 'delaytreat_mean_value.2020.tif')), main = 'Mean Value 2020')
plot(raster(paste0(delay.path, 'delaytreat_mean_value.2022.tif')), main = 'Mean Value 2022')
plot(raster(paste0(delay.path, 'delaytreat_upper_ci.2006.tif')), main = 'Upper CI 2006')
plot(raster(paste0(delay.path, 'delaytreat_upper_ci.2015.tif')), main = 'Upper CI 2015')
plot(raster(paste0(delay.path, 'delaytreat_upper_ci.2020.tif')), main = 'Upper CI 2020')
plot(raster(paste0(delay.path, 'delaytreat_upper_ci.2022.tif')), main = 'Upper CI 2022')
plot(raster(paste0(delay.path, 'delaytreat_lower_ci.2006.tif')), main = 'Lower CI 2006')
plot(raster(paste0(delay.path, 'delaytreat_lower_ci.2015.tif')), main = 'Lower CI 2015')
plot(raster(paste0(delay.path, 'delaytreat_lower_ci.2020.tif')), main = 'Lower CI 2020')
plot(raster(paste0(delay.path, 'delaytreat_lower_ci.2022.tif')), main = 'Lower CI 2022')

par(mfrow = c(1, 2))
plot(raster(paste0(delay.path, 'delaytreat_preddelay_map.2006.tif')), main = 'Preddelay Map 2006')
plot(raster(paste0(delay.path, 'delaytreat_preddelay_map.2022.tif')), main = 'Preddelay Map 2022')
plot(raster(paste0(delay.path, 'delaytreat_mean_value.2006.tif')), main = 'Mean Value 2006')
plot(raster(paste0(delay.path, 'delaytreat_mean_value.2022.tif')), main = 'Mean Value 2022')
plot(raster(paste0(delay.path, 'delaytreat_upper_ci.2006.tif')), main = 'Upper CI 2006')
plot(raster(paste0(delay.path, 'delaytreat_upper_ci.2022.tif')), main = 'Upper CI 2022')
plot(raster(paste0(delay.path, 'delaytreat_lower_ci.2006.tif')), main = 'Lower CI 2006')
plot(raster(paste0(delay.path, 'delaytreat_lower_ci.2022.tif')), main = 'Lower CI 2022')

save.image(paste0(output.dir, output.folder, '/', output.folder, '.RData'))

# # Quick check
# par(mfrow = c(2,2))
# plot(raster(paste0(output.dir,output.folder,'/rasters/',date.folder,'/delayttreat.2006.tif')), main = '2006')
# plot(raster(paste0(output.dir,output.folder,'/rasters/',date.folder,'/delayttreat.2010.tif')), main = '2010')
# plot(raster(paste0(output.dir,output.folder,'/rasters/',date.folder,'/delayttreat.2015.tif')), main = '2015')
# plot(raster(paste0(output.dir,output.folder,'/rasters/',date.folder,'/delayttreat.2020.tif')), main = '2020')
# 
# par(mfrow = c(1,2))
# plot(raster(paste0(output.dir,output.folder,'/rasters/',date.folder,'/delayttreat.2006.tif')), main = '2006')
# plot(raster(paste0(output.dir,output.folder,'/rasters/',date.folder,'/delayttreat.2022.tif')), main = '2022')
# 
# save.image(paste0(output.dir,output.folder,'/',output.folder,'.RData'))
# 
# #################################################################################
################################################has to be removed################
# library(tidyverse)
# library(sf)
# library(paletteer)
# library(viridis)
# library(gganimate)
# 
# blue <- rgb(190/255, 232/255, 255/255)
# green <- rgb(100/255,137/255,73/255)
# admin0_grey_fill <- rgb(217/255, 217/255, 217/255)
# admin0_grey_outline <- rgb(110/255, 110/255, 110/255)
# admin1_grey <- rgb(178/255, 178/255, 178/255)
# admin2_grey <- rgb(204/255, 204/255, 204/255)
# 
# # com <- read_csv('Z:/delay/new_run/outputs/predicted_delaytreat_forrasters_bym_relax.csv')
# map_a0 <- st_read('Z:/master_geometries/Admin_Units/Global/MAP/2021/admin2021_0.shp')
# map_a1 <- read_sf('Z:/master_geometries/Admin_Units/Global/MAP/2021/admin2021_0.shp')
# 
# 
# ##mean regional delaytreatment#######
# com_2022 <- proportional.table %>%
#   filter(year > 2004, location_name != 'Zanzibar') %>%
#   right_join(map_a0, by =  c('location_name' = 'Name_0')) %>% 
#   group_by(location_name) %>%
#   summarise_if(is.numeric, .funs = 'mean', na.rm=T)
# 
# 
# mapsx<- map_a0 %>%
#   left_join(com_2022, by =  c('Name_0' = 'location_name'))
# 
# mapsy<- map_a1 %>%
#   right_join(com_2022, by =  c('Name_0' = 'location_name')) 
# 
# 
# maps<- map_a1 %>%
#   # rename(iso3 = ISO) %>%
#   right_join(proportional.table, by =  c('Name_0' = 'location_name')) %>% 
#   filter(year ==2020) %>%
#   as_tibble() %>% 
#   ggplot()+geom_map(
#     aes( long, lat, map_id = who_region),
#     map = maps)
# 
# 
# maps1<- map_a0 %>%
#   # rename(iso3 = ISO) %>%
#   right_join(proportional.table, by =  c('Name_0' = 'location_name'))# %>% 
#   filter(year ==2020) %>%
#   
#   ggplot()+
#   geom_sf(aes(fill = preddelay_map), color = 'transparent', data = mapsy)+
#     
#   geom_sf(aes(fill = preddelay_map, color = 'white', data = map1))
#   # as_tibble() %>% 
#   # ggplot()+geom_map(
#   #   aes( long, lat, map_id = who_region),
#   #   map = maps)
#   
#   
#   
#   ggplot(data = mapsx)+
#     geom_sf(aes(fill = preddelay_map))+
#     scale_fill_viridis_c(option = 'plasma', trans = 'sqrt')
#     
#     
#   ggplot(data = mapsy)+
#     geom_sf(aes(fill = preddelay_map))+
#     scale_fill_viridis_c(option = 'plasma', trans = 'sqrt')
#     
#     
#     
# 
# 
# years <- 2005:2020
# 
# for(YEAR in years){
#   maps_delay <- proportional.table %>%
#     group_by(who_region, year) %>%
#     summarise_if(is.numeric, .funs = 'mean') %>%
#     left_join(map_a0, by = c('location_name' = 'Name_0')) %>%
#     #st_as_sf() %>%
#     filter(Year == YEAR) %>%
#     ggplot()+
#     geom_sf(map_a0, mapping = aes(geometry = geometry))+
#     geom_sf(mapping = aes(fill = preddelay_map, geometry = geometry))+
#     theme_bw()+
#     scale_fill_viridis_c(option = 'D',limits = c(0, 0.8))+
#     theme(legend.position = 'bottom', legend.key.width = unit(1.5, 'cm'))+
#     theme(
#       panel.background = element_rect(fill = blue),
#       panel.border = element_rect(colour = 'black', fill = NA, size = 0.2),
#       panel.grid.major = element_blank(),
#       panel.grid.minor = element_blank(),
#       axis.title = element_blank(),
#       axis.text = element_blank(),
#       axis.ticks = element_blank(),
#       # legend.justification = c(0, 0),
#       legend.position = 'bottom',
#       legend.background = element_blank(),
#       legend.title = element_text(size = 12, face = 'bold'),
#       legend.text = element_text(size = 11))+
#     labs(fill = 'Proportion of delay treatament', title = YEAR)
# 
#   ggsave(file.path(paste0('Z:delay/new_run/fev_pub_', YEAR, '.png')), width = 10, height = 8, dpi = 300)
# }
# 
# 
# output_shp <- st_zm(output_shp)
# 
# st_write(obj=output_shp, dsn=file.path(output_folder, 'chai/full.shp'), layer='hbhi-map-output', driver='ESRI Shapefile', delete_dsn = TRUE)

# ################################
# ################################
# ################################
# # Make output tables ----
# 
# output_table_map. <- long.polygon.table %>% 
#   dplyr::select(poly.id.var, poly.index.id, pop.verify = pop.adj, year, month) %>% 
#   arrange(year, month, poly.index.id) %>% 
#   bind_cols(map_df(full_results[map_dbl(full_results, length) %>%
#                                   .[. == Npoly* Nvalid.months] %>%
#                                   names], cbind)) 
# 
# # Make shapefiles ----
# 
# map_sf <- poly.shapefile %>% 
#   dplyr::select(poly.index.id) %>%
#   left_join(output_table_map.)
# 
# empty_sf <- dplyr::select(poly.shapefile, poly.index.id)
# 
# bnd <- st_union(empty_sf) %>%
#   st_buffer(0.001)
# 
# #bnd <- empty_sf
# 
# theme_set(theme_bw())
# 
# 
# # Prevalence (under 5s) ----
# # Annual average
# # map_sf %>% 
# #   group_by(year, month)
# maps<- map_a0 %>% 
#   rename(iso3 = ISO) %>% 
#   right_join(com, by = 'iso3') %>% filter(year ==2020) %>% ggplot()+geom_sf(mapping = aes(fill = delay))
# 
# ann_av_sf <- empty_sf %>% 
#   left_join(map_sf %>% 
#               dplyr::select(poly.index.id, pfpr_nore, pred_inc_rates_nores, 
#                             pred_inc_rates_maf_nores,
#                             fraction_true, prev_bg, FOI_pf_district) %>% 
#               st_drop_geometry() %>%
#               as_tibble() %>% 
#               group_by(poly.index.id) %>% 
#               summarise_all(mean))
# 
# pfpr_plot <- ggplot(ann_av_sf) + 
#   geom_sf(aes(fill = pfpr_nore), color = 'transparent') + 
#   geom_sf(data = bnd, fill = 'transparent', color = 'transparent') +
#   scale_fill_viridis_c(option = 'B') +
#   guides(fill = guide_colorbar(title = expression('PfPR 0-5'), title.position = 'top')) +
#   labs(title = 'Prevalence, U5') + 
#   #add_map_watermark('rect', alpha = 0.4, width = 70, x = 0.75, y = 0.03) + 
#   theme_bw() + 
#   theme(legend.position = 'bottom', legend.key.width = unit(1, 'cm'), 
#         legend.key.height = unit(0.2, 'cm'))   
# pfpr_plot
# ggsave(file.path(output_folder, 'chai/png/average/prevalence.png'),
#        width = 5, height = 5, dpi = 600)
# 
# # Monthly 
# map_sf %>% 
#   mutate(month = month(month, label = T)) %>% 
#   ggplot() +
#   geom_sf(aes(fill = pfpr_nore), color = 'transparent') + 
#   # geom_sf(data = bnd, fill = 'transparent', color = 'black') + 
#   scale_fill_viridis(option = 'B') + 
#   guides(fill = guide_colorbar(title = expression('PfPR, 0-5'), title.position = 'top')) +
#   # facet_wrap(~time, nrow = 4) +
#   facet_grid(vars(year), vars(month), switch = 'both') + 
#   #add_map_watermark('square', alpha = 0.4, width = 20, x = 0.75, y = 0.03) + 
#   labs(title = 'Prevalence') + 
#   theme_void() + 
#   theme(legend.position = 'bottom', legend.key.width = unit(1.5, 'cm'), 
#         legend.key.height = unit(0.2, 'cm'), strip.text.y = element_text(angle = 180))
# 
# ggsave(file.path(output_folder, 'chai/png/monthly/prevalence.png'),
#        width = 9, height = 3, dpi = 600)
# 
# # # Seasonality
# tmp <- map_sf %>%
#   seasonality(pfpr) %>%
#   mutate(month = month(month, label = T))
# 
# ggplot(tmp) +
#   geom_sf(aes(fill = seasonal.diff), color = 'transparent') +
#   #geom_sf(data = bnd, fill = 'transparent', color = 'black') +
#   scale_fill_scico(palette = 'vik',
#                    limits = c(-max(abs(tmp$seasonal.diff)),max(abs(tmp$seasonal.diff)))) +
#   guides(fill = guide_colorbar(title = 'Difference from annual average', title.position = 'top')) +
#   facet_wrap(~ month, nrow = 1, strip.position = 'bottom') +
#   #add_map_watermark('square', alpha = 0.4, width = 20, x = 0.75, y = 0.03) +
#   labs(title = 'Prevalence, 0-5') +
#   theme_void() +
#   theme(legend.position = 'bottom', legend.key.width = unit(1.5, 'cm'),
#         legend.key.height = unit(0.2, 'cm'), legend.box.spacing = unit(0.8, 'cm'))
# 
# ggsave(file.path(output_folder, 'chai/png/seasonality/prevalence.png'),
#        width = 12, height = 2.5, dpi = 600)
# 
# pop<- full_results$pop #remade
# check <- full_results$pred_counts_positive/pop*1000
# 
# 
# ggplot(ann_av_sf) + 
#   geom_sf(aes(fill = pred_inc_rates_nores*12), color = 'transparent') + 
#   #geom_sf(data = bnd, fill = 'transparent', color = 'black') +
#   scale_fill_viridis_c(option = 'D') +
#   guides(fill = guide_colorbar(title = 'Cases per 1000 PYO', title.position = 'top')) +
#   labs(title = 'Incidence rate, U5') + 
#   #add_map_watermark('rect', alpha = 0.4, width = 70, x = 0.75, y = 0.03) + 
#   theme_bw() + 
#   theme(legend.position = 'bottom', legend.key.width = unit(1, 'cm'), 
#         legend.key.height = unit(0.2, 'cm'))   
# ggsave(file.path(output_folder, 'chai/png/average/incidence-rate.png'),
#        width = 5, height = 5, dpi = 600)
# 
# ggplot(ann_av_sf) + 
#   geom_sf(aes(fill = pred_inc_rates_maf_nores*12), color = 'transparent') + 
#   #geom_sf(data = bnd, fill = 'transparent', color = 'black') +
#   scale_fill_viridis_c(option = 'D') +
#   guides(fill = guide_colorbar(title = 'Cases per 1000 PYO', title.position = 'top')) +
#   labs(title = 'Malaria-attributable fever rate, U5') + 
#   #add_map_watermark('rect', alpha = 0.4, width = 70, x = 0.75, y = 0.03) + 
#   theme_bw() + 
#   theme(legend.position = 'bottom', legend.key.width = unit(1, 'cm'), 
#         legend.key.height = unit(0.2, 'cm'))   
# ggsave(file.path(output_folder, 'chai/png/average/maf-incidence-rate.png'),
#        width = 5, height = 5, dpi = 600)
# 
# ann_av_sf_inc <- empty_sf %>% 
#   left_join(map_sf %>% 
#               dplyr::select(poly.index.id, pred_counts_positive_nores, pred_counts_positive_community_nores) %>% 
#               st_drop_geometry() %>%
#               as_tibble() %>% 
#               group_by(poly.index.id) %>% 
#               summarise_all(sum))
# 
# hfs_plot <- ggplot(ann_av_sf_inc) + 
#   geom_sf(aes(fill = pred_counts_positive_nores/1000000), color = 'transparent') + 
#   #geom_sf(data = bnd, fill = 'transparent', color = 'black') +
#   scale_fill_viridis_c(option = 'D', trans = 'sqrt') +
#   guides(fill = guide_colorbar(title = 'Total cases, millions', title.position = 'top')) +
#   labs(title = 'Case counts (attending facilties), U5') + 
#   #add_map_watermark('rect', alpha = 0.4, width = 70, x = 0.75, y = 0.03) + 
#   theme_bw() + 
#   theme(legend.position = 'bottom', legend.key.width = unit(1, 'cm'), 
#         legend.key.height = unit(0.2, 'cm'))
# hfs_plot
# ggsave(file.path(output_folder, 'chai/png/average/total-incidence-counts-hfs.png'),
#        width = 5, height = 5, dpi = 600)
# 
# community_plot <- ggplot(ann_av_sf_inc) + 
#   geom_sf(aes(fill = pred_counts_positive_community_nores/1000000), color = 'transparent') + 
#   #geom_sf(data = bnd, fill = 'transparent', color = 'black') +
#   scale_fill_viridis_c(option = 'D', trans = 'sqrt') +
#   guides(fill = guide_colorbar(title = 'Total cases, millions', title.position = 'top')) +
#   labs(title = 'Case counts (community estimate), U5') + 
#   #add_map_watermark('rect', alpha = 0.4, width = 70, x = 0.75, y = 0.03) + 
#   theme_bw() + 
#   theme(legend.position = 'bottom', legend.key.width = unit(1, 'cm'), 
#         legend.key.height = unit(0.2, 'cm'))
# community_plot
# ggsave(file.path(output_folder, 'chai/png/average/total-incidence-counts-community.png'),
#        width = 5, height = 5, dpi = 600)
# 
# 
# library(patchwork)
# # pfpr_plot + inc_plot
# # hfs_plot + community_plot
# 
# ann_av_sf_inc %>% 
#   st_drop_geometry() %>% 
#   ggplot() +
#   geom_point(aes(x = pred_counts_positive_nores, y = pred_counts_positive_community_nores))
# 
# # Monthly 
# inc_plot <- map_sf %>% 
#   mutate(month = month(month, label = T)) %>% 
#   ggplot() +
#   geom_sf(aes(fill = pred_inc_rates_nores*12), color = 'transparent') + 
#   # geom_sf(data = bnd, fill = 'transparent', color = 'black') + 
#   scale_fill_viridis(option = 'D', trans = 'sqrt') + 
#   guides(fill = guide_colorbar(title = 'Cases per 1000 PYO', title.position = 'top')) +
#   labs(title = 'Incidence rate, U5') + 
#   facet_grid(vars(year), vars(month), switch = 'both') + 
#   #add_map_watermark('square', alpha = 0.4, width = 20, x = 0.75, y = 0.03) + 
#   theme_void() + 
#   theme(legend.position = 'bottom', legend.key.width = unit(1.5, 'cm'), 
#         legend.key.height = unit(0.2, 'cm'), strip.text.y = element_text(angle = 180))
# 
# inc_plot
# ggsave(file.path(output_folder, 'chai/png/monthly/incidence-rate.png'),
#        width = 9, height = 3, dpi = 600)
# 
# crude_plot + inc_plot
# 
# # Monthly 
# map_sf %>% 
#   mutate(month = month(month, label = T)) %>% 
#   ggplot() +
#   geom_sf(aes(fill = pred_inc_rates_maf_nores*12), color = 'transparent') + 
#   # geom_sf(data = bnd, fill = 'transparent', color = 'black') + 
#   scale_fill_viridis(option = 'D', trans = 'sqrt') + 
#   guides(fill = guide_colorbar(title = 'Cases per 1000 PYO', title.position = 'top')) +
#   labs(title = 'Malaria-attributable fever rate, U5') + 
#   facet_grid(vars(year), vars(month), switch = 'both') + 
#   #add_map_watermark('square', alpha = 0.4, width = 20, x = 0.75, y = 0.03) + 
#   theme_void() + 
#   theme(legend.position = 'bottom', legend.key.width = unit(1.5, 'cm'), 
#         legend.key.height = unit(0.2, 'cm'), strip.text.y = element_text(angle = 180))
# 
# ggsave(file.path(output_folder, 'chai/png/monthly/maf-incidence-rate.png'),
#        width = 9, height = 3, dpi = 600)
# 
# 
# # Monthly 
# map_sf %>% 
#   mutate(month = month(month, label = T)) %>% 
#   ggplot() +
#   geom_sf(aes(fill = pred_counts_positive_community_nores), color = 'transparent') + 
#   # geom_sf(data = bnd, fill = 'transparent', color = 'black') + 
#   scale_fill_viridis(option = 'D', trans = 'sqrt') + 
#   guides(fill = guide_colorbar(title = 'Cases', title.position = 'top')) +
#   labs(title = 'Case counts, U5') + 
#   facet_grid(vars(year), vars(month), switch = 'both') + 
#   #add_map_watermark('square', alpha = 0.4, width = 20, x = 0.75, y = 0.03) + 
#   theme_void() + 
#   theme(legend.position = 'bottom', legend.key.width = unit(1.5, 'cm'), 
#         legend.key.height = unit(0.2, 'cm'), strip.text.y = element_text(angle = 180))
# 
# ggsave(file.path(output_folder, 'chai/png/monthly/incidence-counts.png'),
#        width = 9, height = 3, dpi = 600)
# 
# ### Fraction True
# 
# ggplot(ann_av_sf) + 
#   geom_sf(aes(fill = fraction_true), color = 'transparent') + 
#   geom_sf(data = bnd, fill = 'transparent', color = 'black') +
#   scico::scale_fill_scico(palette = 'acton', breaks = seq(0,1,0.1)) + 
#   guides(fill = guide_colorbar(title = 'Fraction True', title.position = 'top')) +
#   labs(title = 'Fraction of RDT+ fevers due to malaria') + 
#   #add_map_watermark('rect', alpha = 0.4, width = 70, x = 0.75, y = 0.03) + 
#   theme_bw() + 
#   theme(legend.position = 'bottom', legend.key.width = unit(1, 'cm'), 
#         legend.key.height = unit(0.2, 'cm'))   
# ggsave(file.path(output_folder, 'chai/png/average/fraction_true.png'),
#        width = 5, height = 5, dpi = 600)
# 
# 
# # Background fevers
# 
# 
# ggplot(ann_av_sf) + 
#   geom_sf(aes(fill = prev_bg), color = 'transparent') + 
#   #geom_sf(data = bnd, fill = 'transparent', color = 'black') +
#   scale_fill_viridis_c(option = 'B') +
#   guides(fill = guide_colorbar(title = 'NMFI prevalence', title.position = 'top')) +
#   labs(title = 'Prevalence') + 
#   #add_map_watermark('rect', alpha = 0.4, width = 70, x = 0.75, y = 0.03) + 
#   theme_bw() + 
#   theme(legend.position = 'bottom', legend.key.width = unit(1, 'cm'), 
#         legend.key.height = unit(0.2, 'cm'))   
# 
# ggsave(file.path(output_folder, 'chai/png/average/bg_prevalence.png'),
#        width = 5, height = 5, dpi = 600)
# 
# # Monthly 
# map_sf %>% 
#   mutate(month = month(month, label = T)) %>% 
#   ggplot() +
#   geom_sf(aes(fill = prev_bg), color = 'transparent') + 
#   # geom_sf(data = bnd, fill = 'transparent', color = 'black') + 
#   scale_fill_viridis(option = 'B') + 
#   guides(fill = guide_colorbar(title =  'NMFI prevalence', title.position = 'top')) +
#   # facet_wrap(~time, nrow = 4) +
#   facet_grid(vars(year), vars(month), switch = 'both') + 
#   #add_map_watermark('square', alpha = 0.4, width = 20, x = 0.75, y = 0.03) + 
#   labs(title = 'Prevalence') + 
#   theme_void() + 
#   theme(legend.position = 'bottom', legend.key.width = unit(1.5, 'cm'), 
#         legend.key.height = unit(0.2, 'cm'), strip.text.y = element_text(angle = 180))
# ggsave(file.path(output_folder, 'chai/png/monthly/bg_prevalence.png'),
#        width = 9, height = 3, dpi = 600)
# 
# # Seasonality
# tmp <- map_sf %>%
#   mutate(pred_inc_rate = pred_inc_rates_nores*12) %>% 
#   seasonality(pred_inc_rate) %>%
#   mutate(month = month(month, label = T))
# 
# ggplot(tmp) +
#   geom_sf(aes(fill = seasonal.diff), color = 'transparent') +
#   #geom_sf(data = bnd, fill = 'transparent', color = 'black') +
#   scale_fill_scico(palette = 'vik',
#                    limits = c(-max(abs(tmp$seasonal.diff)),max(abs(tmp$seasonal.diff)))) +
#   guides(fill = guide_colorbar(title = 'Difference from annual average', title.position = 'top')) +
#   labs(title = 'Incidence rate, U5') +
#   facet_wrap(~ month, nrow = 1, strip.position = 'bottom') +
#   #add_map_watermark('square', alpha = 0.4, width = 20, x = 0.75, y = 0.03) +
#   theme_void() +
#   theme(legend.position = 'bottom', legend.key.width = unit(1.5, 'cm'),
#         legend.key.height = unit(0.2, 'cm'), legend.box.spacing = unit(0.8, 'cm'))
# ggsave(file.path(output_folder, 'chai/png/seasonality/incidence-rate.png'),
#        width = 12, height = 2.5, dpi = 600)
# 
# ###
# 
# ###calculate total cases
# 
# map_df <- map_sf %>% st_drop_geometry()
# sum(unique(map_df$pop_nots))
# 
# output_table_map. %>% 
#   group_by(year) %>% 
#   summarise(overall_pred_rate = mean(pred_inc_rates_nores)*12,
#             hf_counts = sum(pred_inc_counts_nores),
#             community_counts = sum(pred_counts_positive_community_nores))
# 
# 
# output_table_map. %>% 
#   group_by(year) %>% 
#   summarise(overall_pred_rate = mean(pred_inc_rates_nores)*12,
#             hf_counts = sum(pred_inc_counts_nores),
#             community_counts = sum(pred_counts_positive_community_nores),
#             hf_counts_true = sum(pred_inc_counts_true_nores),
#             community_counts_true = sum(pred_counts_positive_true_community_nores))
# 
# 
# output_table_map. %>% 
#   summarise(overall_pred_rate = mean(pred_inc_rates_nores)*12,
#             hf_counts = sum(pred_inc_counts_nores),
#             community_counts = sum(pred_counts_positive_community_nores))
# 
# inc.data %>% 
#   group_by(year) %>% 
#   summarise(pop = sum(pop)/12,
#             obs_rate = sum(positive, na.rm = T)/pop*1000*12,
#             obs_counts = sum(positive, na.rm = T))#,
# #raw_obs_counts = sum(raw_positive, na.rm = T))
# 
# 
# inc.data %>% 
#   summarise(pop = sum(pop)/12,
#             obs_rate = sum(positive, na.rm = T)/pop*1000*12,
#             obs_counts = sum(positive, na.rm = T))#,
# #raw_obs_counts = sum(raw_positive, na.rm = T))
# 
# 
# # Export shapefile ---- 
# 
# 
# output_shp <- empty_sf %>% 
#   rename(ID = poly.index.id) %>% 
#   left_join(
#     map_sf %>% 
#       st_drop_geometry() %>% 
#       dplyr::select(id = poly.index.id, name = poly.id.var,
#                     year, month, Counts = pred_inc_counts_nores,
#                     Rate = pred_inc_rates_nores, pfpr = pfpr_nore, ts_pop = pop,
#                     frac = fraction_true) %>% 
#       mutate(Rate = Rate * 12) %>% 
#       rename_all(toupper))

######################################
######################################
# 
# #Bubble plot
# plot(com$preddelay_map[com$year ==2010]~com$preddelay_map[com$year ==2020])
# segments(-3,-3,3,3)
# diagonal
# 
#import population
# pop <- read.csv('Z:/GBD2021/Processing/Stages/06_Table_Populations/Checkpoint_Outputs/20210114/ihme_populations.csv')
# 
# #join population to the file
# com1 <- com %>%
# left_join(pop[pop$age_bin=='All_Ages' &
#              pop$year>2004 &
#              pop$year<2023 &
#              pop$admin_unit_level=='ADMIN0', ], by= c('admin_unit_name'='country_name', 'year', 'iso3', 'who_region'))
# 
# write.csv(com1, 'Z:/delay/new_run/outputs/predicted_delaytreat_forrasters_bym_relax_with_pop.csv')
