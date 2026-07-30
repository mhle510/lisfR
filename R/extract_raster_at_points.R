#' Extract raster stack values at point locations
#'
#' Extracts values from a multi-layer \code{SpatRaster} at specified point
#' locations and appends them to the input data frame.
#'
#' @param stack_raster A \code{SpatRaster} object (single or multi-layer).
#' @param points       A \code{data.frame} containing point metadata including
#'                     coordinate columns.
#' @param lat_col      Name of the latitude  column in \code{points}. Default \code{"lat"}.
#' @param lon_col      Name of the longitude column in \code{points}. Default \code{"lon"}.
#' @param round_digits Integer. Number of decimal places to round extracted
#'                     values. Default \code{3}. Set to \code{NULL} to skip rounding.
#'
#' @return A \code{data.frame} combining the original \code{points} columns
#'         with the extracted raster values appended as new columns.
#'
#' @importFrom terra vect crs extract
#' @importFrom dplyr select bind_cols mutate across everything
#'
#' @examples
#' \dontrun{
#' result <- extract_raster_at_points(
#'   stack_raster = my_raster_stack,
#'   points       = my_locations_df,
#'   lat_col      = "lat",
#'   lon_col      = "lon",
#'   round_digits = 3
#' )
#' }
#'
#' @export
extract_raster_at_points <- function(stack_raster,
                                     points,
                                     lat_col      = "lat",
                                     lon_col      = "lon",
                                     round_digits = 3) {
  
  # ── Input checks ────────────────────────────────────────────────────────────
  if (!inherits(stack_raster, "SpatRaster")) {
    stop("`stack_raster` must be a SpatRaster object (terra package).")
  }
  if (!is.data.frame(points)) {
    stop("`points` must be a data.frame.")
  }
  if (!lat_col %in% names(points)) {
    stop(sprintf("Latitude column '%s' not found in `points`.", lat_col))
  }
  if (!lon_col %in% names(points)) {
    stop(sprintf("Longitude column '%s' not found in `points`.", lon_col))
  }
  
  # ── Convert points to SpatVector ────────────────────────────────────────────
  pts_vect <- terra::vect(
    points,
    geom = c(lon_col, lat_col),
    crs  = terra::crs(stack_raster)
  )
  
  # ── Extract raster values ────────────────────────────────────────────────────
  #The ID column is automatically added by terra::extract() — it's just a row index Terra adds internally. 
  extracted <- terra::extract(stack_raster, pts_vect) |>
    dplyr::select(-ID)
  
  # ── Optional rounding ────────────────────────────────────────────────────────
  if (!is.null(round_digits)) {
    extracted <- extracted |>
      dplyr::mutate(dplyr::across(dplyr::everything(),
                                  ~ round(.x, round_digits)))
  }
  
  # ── Append to original points data frame ────────────────────────────────────
  result <- dplyr::bind_cols(points, as.data.frame(extracted))
  
  return(result)
}