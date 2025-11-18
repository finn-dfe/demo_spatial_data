library(sf)
 
# load geojson data.
folder<-"LA_json"
shp_path <- paste0("./data/", folder, "/", list.files(path = paste0("./data/", folder)))
las_json <- sf::st_read(shp_path) 

# load shapefile data
folder<-"LA_shp"
shp_path <- paste0("./data/", folder, "/", list.files(path = paste0("./data/", folder)))
las_shp <- sf::st_read(shp_path)
#??
#
shp_file <- grep("\\.shp$", shp_path, value=T)
las_shp <- sf::st_read(shp_file)




## what does the data look like?
plot(las_shp$geometry)

plot(las_json$geometry)


#what if we combine this with other spatial data?
london<-load_london_2()
plot(las_shp$geometry)
points(london$geometry, col="red", lwd=10)
## ?? why is this not right?

# investigate -----

print(london)
print(las_shp)
sf::st_crs(london) == sf::st_crs(las_shp)

# solution ------
# with sf we can transform the crs of a geometry so that they match
# you need to be careful with st_transform because not all crs can
# transform into any other crs.
las_shp_transform <- sf::st_transform(las_shp, crs=sf::st_crs(london))
sf::st_crs(london) == sf::st_crs(las_shp_transform)

plot(las_shp_transform$geometry)
points(london$geometry, col="red", lwd=10)
