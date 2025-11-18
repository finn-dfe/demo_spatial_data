library(ggplot2)
library(leaflet)
library(sf)
library(dplyr)
library(readxl)

#load publication data to have some numeric LA data
folder<-"LA_nffpub"
file_path <- paste0("./data/", folder, "/", list.files(path = paste0("./data/", folder)))
la_data <- readxl::read_excel(file_path, sheet=1)


# load geojson data -- this is because we want to make a leaflet plot later
# and web applications typically work in WGS84 
folder<-"LA_json"
shp_path <- paste0("./data/", folder, "/", list.files(path = paste0("./data/", folder)))
las_json <- sf::st_read(shp_path) 


# Join the NFF data with shapefile data. ------

# in an ideal world we join on the LA code, but our pub data doesn't have that, so
# we'll just join by name instead..

nff_with_json <- la_data %>%
  left_join(
    las_json, 
    by=c("la_name"="CTYUA24NM")
  )

nff_with_json_incomplete <- la_data %>%
  left_join(
    las_json %>% filter(CTYUA24NM!="Nottingham"), 
    by=c("la_name"="CTYUA24NM")
  )


# when working with sfc objects (the class of sf geometry columns) we can't use "is.na" to find nonmatches
# we need to instead use "sf::st_is_empty"
class(nff_with_json$geometry)  

any(is.na(nff_with_json$geometry)) == any(is.na(nff_with_json_incomplete$geometry))

any(st_is_empty(nff_with_json$geometry)) == any(st_is_empty(nff_with_json_incomplete$geometry))

nff_with_json_incomplete %>% 
  filter(st_is_empty(geometry))


# Now let's plot it!
plot(nff_with_json)
# ???

#because we joined our geometry onto a data.frame, the object is not an sf object anymore
# so doesn't have crs etc. we 
nff_with_json_sf <- sf::st_as_sf(nff_with_json, crs = sf::st_crs(las_json))

plot(nff_with_json_sf)
plot(nff_with_json_sf$geometry)
#notice that we now only plot the regions in England because of our left_join
# if we instead had a right join or left joined the la data onto our map data, then the crs/object
# would have been maintained

# add data to the map ------

# we can do this in base plotting with col = palette(data)
# we need to define a palette to assign numbers to

palette <- colorRampPalette(c("blue", "red"))(152) #152 distinct values because we assign them based on the number of LAs
plot(nff_with_json_sf$geometry, col = palette[rank(nff_with_json_sf$provisional_nff_funding_pp_inc_prem)], pch = 10)

#if we assign colour based on the value rather than just the value's rank...
palette <- colorRampPalette(c("blue", "red"))(152)
# Scale values to match palette length
scaled_index <- as.numeric(cut(nff_with_json_sf$provisional_nff_funding_pp_inc_prem, breaks = 152))
plot(nff_with_json_sf$geometry, col = palette[scaled_index], pch = 10)
#it highlights London a bit more as having higher funding, rather than just the rank.


# it's a bit simpler to not have to think about the palette so much, and use ggplot (more user-friendly)
# this also means we don't need to self-define the legend 
# (which I was too lazy to do above but inolves lots of manual steps like making an image for the colour bar...)

simple_choro_map <- nff_with_json_sf %>% 
  ggplot(aes(fill = provisional_nff_funding_pp_inc_prem)) + # create a ggplot object and 
  # change its fill colour according to median_age
  geom_sf() # plot all local authority geometries
simple_choro_map


# a colour palette can massively affect a map's message/impact, lots of pre-made available through packages
library(viridis)

pretty_choro_map <- nff_with_json_sf %>% 
  ggplot(aes(fill = provisional_nff_funding_pp_inc_prem)
         ) + 
  geom_sf(colour = "black") + # Adding 'colour = NA' removes boundaries 
  # around each LA
  viridis::scale_fill_viridis("Per pupil (prov) funding") + # Changes our colour scale to 
  # viridis and sets the fill title.
  theme_void() # removes unnecessary background grid and axes
  
pretty_choro_map

#or if we don't want outlines...
pretty_choro_map2 <- nff_with_json_sf %>% 
  ggplot(aes(fill = provisional_nff_funding_pp_inc_prem)
         ) + 
  geom_sf(colour = NA) + # Adding 'colour = NA' removes boundaries 
  # around each LA
  viridis::scale_fill_viridis("Per pupil (prov) funding") + # Changes our colour scale to 
  # viridis and sets the fill title.
  theme_void() # removes unnecessary background grid and axes
  
pretty_choro_map2





# Interractive map? -----
library(leaflet)

# Define color palette based on the numeric variable we want to plot.
pal <- colorNumeric(
  palette = "viridis",  # same as ggplot viridis
  domain = nff_with_json_sf$provisional_nff_funding_pp_inc_prem
)

# Create leaflet map
leaflet(nff_with_json_sf) %>%
  addTiles() %>%  # Base map tiles
  addPolygons(
    fillColor = ~pal(provisional_nff_funding_pp_inc_prem),
    color = "black",  # No borders
    fillOpacity = 0.8,
    popup = ~paste0("Funding: £", round(provisional_nff_funding_pp_inc_prem, 2))
  ) %>%
  addLegend(
    pal = pal,
    values = ~provisional_nff_funding_pp_inc_prem,
    title = "Per pupil (prov) funding",
    position = "bottomright"
  )

#we change the output in this one so need to define a new palette

# Define color palette based on the numeric variable we want to plot.
pal <- colorNumeric(
  palette = "viridis",  # same as ggplot viridis
  domain = nff_with_json_sf$provisional_pct_change_pp_inc_grants_prem
)

# change the map tiles?
# Create leaflet map
leaflet(nff_with_json_sf) %>%
  addProviderTiles("CartoDB.Positron") %>%  # change map base tiles
  addPolygons(
    fillColor = ~pal(provisional_pct_change_pp_inc_grants_prem),
    color = "black", 
    fillOpacity = 0.8,
    popup = ~paste0("Change in funding for ",la_name, ":", round(provisional_pct_change_pp_inc_grants_prem*100, 2), "%")
  ) %>%
  addLegend(
    pal = pal,
    values = ~provisional_pct_change_pp_inc_grants_prem,
    title = "Per pupil funding change (baseline inc grants)",
    position = "bottomright"
  )

