library(sf)
library(dplyr)

# load shapefile data
folder<-"LA_shp"
shp_path <- paste0("./data/", folder, "/", list.files(path = paste0("./data/", folder)))
shp_file <- grep("\\.shp$", shp_path, value=T)
las_shp <- sf::st_read(shp_file)

#we can treat sf objects like a data.frame
bristol <- las_shp[las_shp$CTYUA24NM=="Bristol, City of",]
#sf has various spatial manipulations function like st_buffer
# which creates a buffer around the given geometry.
bristol_buffer <- sf::st_buffer(bristol$geometry, 5000)

# what does 5000 mean in this context?
# investigate -----
#we know the CRS is important for this
sf::st_crs(bristol)
#
# in the CRS we can find LENGTHUNIT["metre",1] -- so 5000 is 5000m = 5km.
#does this make sense in context?
plot(bristol_buffer, border="red")
plot(bristol$geometry, add=T)

#what if we plot the other LAs?
nonbristol <- las_shp[las_shp$CTYUA24NM!="Bristol, City of",]
plot(nonbristol$geometry, add=T)

# Moving on... -----
#what if we wanted to find out which LAs were within, say, 20km of bristol?

# we can do this using st_within(geom1, geom2) 
bristol_buffer_20km <- sf::st_buffer(bristol$geometry, 20000)

# Create an indicator column in nonbristol
nonbristol$within_20km <- lengths(st_intersects(nonbristol$geometry, bristol_buffer_20km)) > 0

#now filter to only where this is true, and plot.
within_20km <- nonbristol[nonbristol$within_20km,]

#lets plot this
plot(within_20km$geometry)
plot(bristol$geometry,add=T,border="red")
plot(bristol_buffer_20km,add=T, border="green")

#what if we wanted the whole LA to be within 20km
# we can use st_within
nonbristol$all_lessthan_20km <- lengths(st_within(nonbristol$geometry, bristol_buffer_20km)) > 0

all_20km <- nonbristol[nonbristol$all_lessthan_20km,]
plot(all_20km$geometry)
plot(bristol$geometry,add=T,border="red")
plot(bristol_buffer_20km,add=T, border="green")


## note that you can also use sf functions with dplyr pipes
library(dplyr)

all_20km <- nonbristol %>%
  mutate(all_lessthan_20km = lengths(sf::st_within(geometry, bristol_buffer_20km)) > 0) %>%
  filter(all_lessthan_20km)


# What about other types of objects? -----
# we can use e.g. polygons and points together in spatial functions.

# we can calculate polygon "centroids" - the centre of the polygon - as a point object
bristol_centroid <- st_coordinates(st_centroid(bristol$geometry))

plot(bristol$geometry)
points(bristol_centroid)

# let's do something weird with that point ---
bristol_centroid_y <- bristol_centroid[2]  # Y coordinate

# Compute lowest border point for each polygon
las_shp <- las_shp %>%
  mutate(
    min_y = sapply(st_geometry(.), function(g) min(st_coordinates(g)[, 2]))
  )

# Filter polygons whose lowest point is above Bristol's centroid
above_bristol <- las_shp %>%
  filter(min_y > bristol_centroid_y)

not_above_bristol <- las_shp %>%
  filter(!(CTYUA24NM %in% above_bristol$CTYUA24NM))

# Shift these polygons north by 100 km (100,000 meters)
shift_distance <- 100000
above_bristol$geometry_shifted <- st_geometry(above_bristol) + cbind(0, shift_distance)

# Plot original vs shifted
#plot(las_shp$geometry, col = "lightgrey", main = "Polygons Shifted North by 10km")
#plot(above_bristol$geometry, col = "lightblue")
plot(above_bristol$geometry_shifted, col = rgb(1, 0, 0, 0.5),
  ylim=c(min(st_coordinates(not_above_bristol$geometry)[, 2])-100,
          max(st_coordinates(above_bristol$geometry)[, 2])+100)
      )
plot(not_above_bristol$geometry,add=T)
points(st_centroid(bristol$geometry), col = "black", pch = 16)