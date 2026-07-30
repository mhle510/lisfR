#' Load the Bundled World Country Boundary Shapefile
#'
#' @description 
#' Loads the world country boundary shapefile bundled inside the \code{lisfR} 
#' package (\code{inst/spatialdata/}), avoiding external dependencies on 
#' \code{rnaturalearth}/\code{rnaturalearthdata}.
#'
#' @return An \code{sf} object with world country boundaries.
#' @export
get_world_boundary <- function() {
  
  shp_path <- system.file("spatialdata", "world_unique_countries.shp", package = "lisfR")
  
  if (shp_path == "") {
    stop("Could not find 'world_unique_countries.shp' inside the installed lisfR package. ",
         "Please confirm it exists under inst/spatialdata/ and reinstall the package.")
  }
  
  world <- sf::st_read(shp_path, quiet = TRUE)
  return(world)
}