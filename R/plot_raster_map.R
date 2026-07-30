#' Plot a raster layer over a global Earth basemap
#'
#' @description
#' Overlays a \code{SpatRaster} layer on a world basemap using ggplot2 and
#' tidyterra. Intended for quick spatial diagnostics of lisfR outputs.
#'
#' @param raster_obj  A \code{SpatRaster} object.
#' @param layer       Layer index or name to plot (default = \code{1}).
#' @param title       Plot title string.
#' @param subtitle    Plot subtitle string (optional, default = \code{NULL}).
#' @param palette     Viridis palette option: \code{"viridis"}, \code{"magma"},
#'                    \code{"inferno"}, \code{"plasma"}, \code{"Blues"}, etc.
#'                    (default = \code{"viridis"}).
#' @param na_color    Color for NA values (default = \code{"grey80"}).
#' @param legend_name Label for the color legend (default = \code{"Value"}).
#' @param xlim        Longitude limits as \code{c(min, max)}
#'                    (default = \code{c(-180, 180)}).
#' @param ylim        Latitude limits as \code{c(min, max)}
#'                    (default = \code{c(-90, 90)}).
#'
#' @return A \code{ggplot} object.
#'
#' @examples
#' \dontrun{
#' ras <- nc_to_raster("file.nc", var_names = "SoilMoist_tavg", nc_type = "lis")
#' p <- plot_raster_map(ras,
#'                      title       = "Soil Moisture",
#'                      legend_name = "m3/m3")
#' print(p)
#' }
#'
#' @importFrom ggplot2 ggplot geom_sf coord_sf scale_fill_viridis_c labs
#'             theme_bw theme element_text element_line unit aes
#' @importFrom tidyterra geom_spatraster
#' @importFrom rnaturalearth ne_countries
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
  
  # -- World basemap ----------------------------------------------------------
  world <- rnaturalearth::ne_countries(scale = "medium", returnclass = "sf")
  
  # -- Select single layer ----------------------------------------------------
  ras_layer <- raster_obj[[layer]]
  
  # -- Build plot -------------------------------------------------------------
  p <- ggplot2::ggplot() +
    tidyterra::geom_spatraster(data = ras_layer, na.rm = TRUE) +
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