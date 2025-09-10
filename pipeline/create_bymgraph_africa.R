
## Load Libraries
library(spdep)
library(sf)
library(sp)
library(lwgeom)

# Read data
am.shp <- st_read("Z:/delay/shapefiles/All_Africa.shp", quiet = T)
#plot(am.shp)

# Make a Graph
nb.am.pred <- poly2nb(am.shp)
summary(nb.am.pred) 
nb.am.mat.pred <- nb2mat(nb.am.pred, style = 'B', zero.policy = TRUE)
fields::image.plot(nb.am.mat.pred)

# Plot to see countries - to fix those without neighbours
library(tmap)

tmap_options(max.categories = 50) # may need to change this to max no. polygin for it to plt correctly
tmap_options(check.and.fix = TRUE)

tmap_mode("view")
tm_shape(am.shp) +
  tm_polygons("area_name", colour = "transparent", fill = "transparent", size = 0.1,
              alpha = 0.2, legend.show = F)

unique(am.shp$area_name)

# Manually connect countries without neighbours
# 4 regions with no links:
# 23 26 37 41
#23 = "Madagascar"
#26 = "Sao Tome And Principe" 
#37 = "Comoros" 
#41 = "Cape Verde" 

# 23 = " Madagascar neighbours
## Tanzania  = 4
nb.am.mat.pred[23,4]<-1
nb.am.mat.pred[4,23]<-1
## Mozambique  = 17
nb.am.mat.pred[23,17]<-1
nb.am.mat.pred[17,23]<-1
## Comoros = 37
nb.am.mat.pred[23,37]<-1
nb.am.mat.pred[37,23]<-1

# 26= Sao Tome And Principe neighbours
## Gabon = 32
nb.am.mat.pred[26,32]<-1
nb.am.mat.pred[32,26]<-1
## Equatorial Guinea = 35
nb.am.mat.pred[26,35]<-1
nb.am.mat.pred[35,26]<-1
## Cameroon = 42
nb.am.mat.pred[26,42]<-1
nb.am.mat.pred[42,26]<-1

# 37 = Comoros neighbours
## Tanzania = 4
nb.am.mat.pred[37,4]<-1
nb.am.mat.pred[4,37]<-1
## Madagascar = 23 # Done
## Mayotte = Not included at the moment
## Mozambique  = 17
nb.am.mat.pred[37,17]<-1
nb.am.mat.pred[17,37]<-1

# 41= Cape Verde neighbours
## Gambia = 30
nb.am.mat.pred[41,30]<-1
nb.am.mat.pred[30,41]<-1
## Senegal = 11
nb.am.mat.pred[41,11]<-1
nb.am.mat.pred[11,41]<-1

# Save the Graph
save(nb.am.mat.pred, file = "Z:/delay/shapefiles/nb.am.mat.pred_africa.Rdata")


# ## Another alternative with _sf?? (Not run)
# p <- read_sf("Z:/delay/shapefiles/All_Africa.shp")
# p.nb <- poly2nb(p)
# summary(p.nb) 
# plot(st_geometry(p), border="grey")
# p.pred <- nb2mat(p.nb, style = 'B', zero.policy = TRUE)
# fields::image.plot(p.pred)

