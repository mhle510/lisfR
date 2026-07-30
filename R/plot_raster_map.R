#' Plot a Raster Layer Over a World Basemap
#'
#' @description
#' Overlays a \code{SpatRaster} layer on a world basemap using \code{ggplot2}.
#' Uses the bundled world boundary shapefile (see \code{get_world_boundary()}) 
#' instead of external packages like \code{rnaturalearth} or \code{tidyterra}, 
#' making this function reliable on HPC systems where source compilation of 
#' spatial packages can be unstable.
#'
#' @param raster_obj  A \code{terra::SpatRaster} object.
#' @param layer       Layer index or name to plot (default = \code{1}).
#' @param title       Plot title string.
#' @param subtitle    Plot subtitle string (optional, default = \code{NULL}).
#' @param palette     Viridis palette option: \code{"viridis"}, \code{"magma"},
#'                    \code{"inferno"}, \code{"plasma"} (default = \code{"viridis"}).
#' @param na_color    Color for NA values (default = \code{"grey80"}).
#' @param legend_name Label for the color legend (default = \code{"Value"}).
#' @param xlim        Longitude limits as \code{c(min, max)} (default = \code{c(-180, 180)}).
#' @param ylim        Latitude limits as \code{c(min, max)} (default = \code{c(-90, 90)}).
#'
#' @return A \code{ggplot} object.
#'
#' @examples
#' \dontrun{
#' ras <- nc_to_raster("file.nc", var_names = "SoilMoist_tavg", nc_type = "lis")
#' p <- plot_raster_map(ras, title = "Soil Moisture", legend_name = "m3/m3")
#' print(p)
#' }
#'
#' @importFrom ggplot2 ggplot geom_raster geom_sf coord_sf scale_fill_viridis_c 
#'             labs theme_bw theme element_text element_line unit aes
#'
#' @export
plot_raster_map <- function(raster_obj,
                            layer       = 1,
                            title       = "Raster Map",
                            subtitle    = NULL,
                            palette     = "viridis",
                            na_color    = "grey80",
                            legend_name = "Value",
                            xlim        = c(-180, 180),
                            ylim        = c(-90, 90)) {
  
  # -- World basemap (bundled shapefile, no external package needed) --------
  world <- get_world_boundary()
  
  # -- Select single layer and convert to plain data frame -------------------
  ras_layer <- raster_obj[[layer]]
  ras_df <- terra::as.data.frame(ras_layer, xy = TRUE, na.rm = TRUE)
  
  # The 3rd column is the value column regardless of original layer name
  names(ras_df)[3] <- "value"
  
  # -- Build plot --------------------------------------------------------------
  p <- ggplot2::ggplot() +
    ggplot2::geom_raster(data = ras_df, ggplot2::aes(x = x, y = y, fill = value)) +
    ggplot2::geom_sf(data = world,
                     fill      = NA,
                     color     = "grey30",
                     linewidth = 0.2) +
    ggplot2::scale_fill_viridis_c(
      option   = palette,
      na.value = na_color,
      name     = legend_name
    ) +
    ggplot2::coord_sf(xlim = xlim, ylim = ylim, expand = FALSE) +
    ggplot2::labs(
      title    = title,
      subtitle = subtitle,
      x        = "Longitude",
      y        = "Latitude"
    ) +
    ggplot2::theme_bw(base_size = 11) +
    ggplot2::theme(
      plot.title       = ggplot2::element_text(face = "bold", size = 13),
      plot.subtitle    = ggplot2::element_text(size = 10, color = "grey40"),
      legend.position  = "bottom",
      legend.key.width = ggplot2::unit(2, "cm"),
      panel.grid       = ggplot2::element_line(color = "grey90", linewidth = 0.3)
    )
  
  return(p)
}