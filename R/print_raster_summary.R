#' Print a diagnostic summary of a SpatRaster object
#'
#' @description
#' Prints a formatted summary of a \code{SpatRaster} including dimensions,
#' CRS, extent, and value range of the first layer. Useful for quick
#' validation after loading with \code{nc_to_raster}.
#'
#' @param raster_obj  A \code{SpatRaster} object.
#' @param var_name    Character string label for display only
#'                    (default = \code{"Variable"}).
#'
#' @return Invisibly returns \code{NULL}. Called for its side effect of
#'         printing to the console.
#'
#' @examples
#' \dontrun{
#' ras <- nc_to_raster("file.nc", var_names = "SoilMoist_tavg", nc_type = "lis")
#' print_raster_summary(ras, var_name = "SoilMoist_tavg")
#' }
#'
#' @importFrom terra nlyr nrow ncol crs ext global
#'
#' @export
print_raster_summary <- function(raster_obj, var_name = "Variable") {
  
  cat("\n", strrep("-", 50), "\n", sep = "")
  cat(" Variable  :", var_name, "\n")
  cat(" Dimensions:", terra::nrow(raster_obj),
      "rows x",    terra::ncol(raster_obj), "cols\n")
  cat(" Layers    :", terra::nlyr(raster_obj), "\n")
  cat(" CRS       :", terra::crs(raster_obj, describe = TRUE)$name, "\n")
  cat(" Extent    :",
      paste(round(terra::ext(raster_obj)[1:4], 3), collapse = ", "), "\n")
  cat(" Value range (layer 1): [",
      round(terra::global(raster_obj[[1]], "min", na.rm = TRUE)[[1]], 4), ", ",
      round(terra::global(raster_obj[[1]], "max", na.rm = TRUE)[[1]], 4), "]\n",
      sep = "")
  cat(strrep("-", 50), "\n")
  
  invisible(NULL)
}