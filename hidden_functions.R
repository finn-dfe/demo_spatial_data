load_london_1 <- function(){
  london_raw<-data.frame(
    name = c("London"), 
    language = c("English"),
    lon = c(529246), 
    lat = c(181000))

  london <- sf::st_as_sf(london_raw, 
                       coords = c("lon", "lat"),
                       crs = 27700) 
}

load_london_2 <- function(){
  london_raw<-data.frame(
    name = c("London"), 
    language = c("English"),
    lon = c(-0.1), 
    lat = c(51.5))

  london <- sf::st_as_sf(london_raw, 
                       coords = c("lon", "lat"),
                       crs = 4230) 
}