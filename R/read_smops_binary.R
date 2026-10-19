#' (Internal) Read a SMOPS 1-km Binary Soil Moisture File
#'
#' @description
#' Reads a headerless SMOPS (Soil Moisture Operational Products System) 1-km
#' binary file into a single-layer \code{terra::SpatRaster}. The file holds
#' 32-bit floats for a 4000 (lat) x 8000 (lon) grid covering
#' -140 to -60 longitude and 20 to 60 latitude (0.01 degree cells). The file is
#' written row by row starting from the SOUTHERN edge (checked against a land
#' mask: valid cells fall on land only after a north-south flip), so the raster
#' is flipped vertically after reading.
#'
#' @param dat_file Character. Path to the binary \code{.dat} file.
#' @param layer_name Character or \code{NULL}. Layer name. If \code{NULL}, it is
#'   built from the 8-digit date in the file name (e.g. \code{"SMOPS_20200101"}).
#' @param missing_value Numeric. Value to convert to \code{NA}. Non-finite values
#'   (NaN, Inf) are always set to \code{NA}. Default \code{-9999}, the fill value
#'   used in SMOPS files.
#' @param nrows,ncols Integer. Grid size (default 4000 x 8000).
#' @param endian Character. Byte order, \code{"little"} (default) or \code{"big"}.
#'
#' @return A single-layer \code{terra::SpatRaster} in WGS84 lon/lat.
#' @keywords internal
.read_smops_binary <- function(dat_file, layer_name = NULL, missing_value = -9999,
                               nrows = 4000, ncols = 8000, endian = "little") {
  
  if (!file.exists(dat_file)) {
    stop("The file '", dat_file, "' does not exist.")
  }
  
  n_cells  <- nrows * ncols
  expected <- n_cells * 4  # 4 bytes per float
  actual   <- file.size(dat_file)
  if (actual != expected) {
    stop("SMOPS file size mismatch: expected ", expected, " bytes (",
         ncols, " x ", nrows, " floats) but found ", actual, " bytes.")
  }
  
  vals <- readBin(dat_file, what = "numeric", n = n_cells, size = 4, endian = endian)
  
  vals[!is.finite(vals)] <- NA
  if (!is.null(missing_value) && is.finite(missing_value)) {
    vals[vals == missing_value] <- NA
  }
  
  r <- terra::rast(nrows = nrows, ncols = ncols,
                   xmin = -140, xmax = -60, ymin = 20, ymax = 60,
                   crs = "+proj=longlat +datum=WGS84 +ellps=WGS84 +towgs84=0,0,0")
  terra::values(r) <- vals  # fills row by row from the top-left cell
  # File rows run south -> north, but terra expects north -> south
  r <- terra::flip(r, direction = "vertical")
  
  if (is.null(layer_name)) {
    date_str <- regmatches(basename(dat_file), regexpr("[0-9]{8}", basename(dat_file)))
    layer_name <- if (length(date_str) == 1) paste0("SMOPS_", date_str) else "SMOPS"
  }
  names(r) <- layer_name
  
  return(r)
}
