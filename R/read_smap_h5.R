# SMAP L3 grid definitions (internal).
# EASE-Grid 2.0 global cylindrical equal-area (EPSG:6933). In the L3 files the
# corner coordinates are cell EDGES (checked against the files' own
# latitude/longitude arrays). The exact cell size is -2 * x_corner / ncol metres
# (36 km: 36032.2 m; 9 km: 9008.055 m).
.smap_products <- list(
  smap_smp   = list(nrow = 406,  ncol = 964,  label = "SPL3SMP (36 km)"),
  smap_smp_e = list(nrow = 1624, ncol = 3856, label = "SPL3SMP_E (9 km)")
)
.smap_x_corner <- -17367530.45
.smap_y_corner <-   7314540.83

#' (Internal) Read a SMAP L3 Soil Moisture HDF5 File as WGS84
#'
#' @description
#' Reads a SMAP L3 passive soil moisture file (SPL3SMP 36 km or SPL3SMP_E 9 km)
#' with \pkg{hdf5r} and returns a WGS84 (lon/lat) \code{terra::SpatRaster} with
#' the same number of rows and columns as the file (longitude step
#' 360/ncol, latitude from -top to +top where top is the latitude of the
#' EASE-Grid top edge). Resampling is nearest neighbour, so original values are
#' kept.
#'
#' Masks, applied in this order: (1) fill value (\code{_FillValue}, default
#' -9999); (2) if \code{qc = TRUE}, \code{retrieval_qual_flag} not in
#' \code{flags_keep} (0 = recommended, 8 = freeze/thaw failed but SM usable);
#' (3) if \code{qc = TRUE}, values outside \code{sm_range}.
#'
#' @param h5_file Character. Path to the \code{.h5} file.
#' @param product Character. \code{"smap_smp"} (36 km) or \code{"smap_smp_e"} (9 km).
#' @param var_names Character vector or missing. Any of \code{"sm_am"},
#'   \code{"sm_pm"}, \code{"sm_com"} (mean of AM and PM where both exist, else
#'   the one that exists). Default: all three.
#' @param qc Logical. Apply the QC-flag and range masks (default \code{TRUE}).
#' @param flags_keep Integer vector. QC flags to keep (default \code{c(0, 8)}).
#' @param sm_range Numeric length 2. Valid range (default \code{c(0.001, 0.65)}).
#'
#' @return A \code{terra::SpatRaster} with one layer per requested variable.
#' @keywords internal
.read_smap_h5 <- function(h5_file, product, var_names = NULL, qc = TRUE,
                          flags_keep = c(0L, 8L), sm_range = c(0.001, 0.65)) {
  
  if (!requireNamespace("hdf5r", quietly = TRUE)) {
    stop("Reading SMAP HDF5 files needs the 'hdf5r' package: install.packages(\"hdf5r\")")
  }
  if (!file.exists(h5_file)) stop("The file '", h5_file, "' does not exist.")
  prod <- .smap_products[[product]]
  if (is.null(prod)) stop("Unknown SMAP product: ", product)
  
  all_layers <- c("sm_am", "sm_pm", "sm_com")
  if (is.null(var_names)) var_names <- all_layers
  bad <- setdiff(var_names, all_layers)
  if (length(bad) > 0) {
    stop("Unknown SMAP layer(s): ", paste(bad, collapse = ", "),
         ". Use any of: ", paste(all_layers, collapse = ", "))
  }
  
  f <- hdf5r::H5File$new(h5_file, mode = "r")
  on.exit(try(f$close_all(), silent = TRUE), add = TRUE)
  
  # matrix as hdf5r returns it -> rows (north to south) x cols (west to east)
  as_rows_cols <- function(m) {
    d <- dim(m)
    if (all(d == c(prod$nrow, prod$ncol))) m
    else if (all(d == c(prod$ncol, prod$nrow))) t(m)
    else stop("Unexpected grid ", d[1], " x ", d[2], " for ", prod$label,
              " (expected ", prod$nrow, " x ", prod$ncol, "). Wrong 'nc_type'?")
  }
  
  read_one <- function(sm_path, flag_path) {
    if (!(sm_path %in% hdf5r::list.datasets(f, recursive = TRUE))) return(NULL)
    ds   <- f[[sm_path]]
    fill <- tryCatch(hdf5r::h5attr(ds, "_FillValue"), error = function(e) -9999)
    sm   <- as_rows_cols(hdf5r::readDataSet(ds))
    sm[!is.finite(sm) | sm == fill] <- NA                          # 1. fill
    if (qc) {
      if (flag_path %in% hdf5r::list.datasets(f, recursive = TRUE)) {
        fl <- as_rows_cols(hdf5r::readDataSet(f[[flag_path]]))
        sm[!(fl %in% flags_keep)] <- NA                            # 2. QC flag
      } else {
        warning("QC flag not found: ", flag_path, " -- only fill masking applied")
      }
      sm[!is.na(sm) & (sm < sm_range[1] | sm > sm_range[2])] <- NA # 3. range
    }
    sm
  }
  
  base <- "Soil_Moisture_Retrieval_Data_"
  am <- read_one(paste0(base, "AM/soil_moisture"),    paste0(base, "AM/retrieval_qual_flag"))
  pm <- read_one(paste0(base, "PM/soil_moisture_pm"), paste0(base, "PM/retrieval_qual_flag_pm"))
  if (is.null(am) && is.null(pm)) {
    stop("No soil moisture datasets found in '", basename(h5_file), "'.")
  }
  
  # native EASE-Grid 2.0 raster (corner values are cell edges)
  res_m <- -2 * .smap_x_corner / prod$ncol
  mk <- function(m) {
    r <- terra::rast(m)
    terra::crs(r) <- "EPSG:6933"
    terra::ext(r) <- c(.smap_x_corner, .smap_x_corner + prod$ncol * res_m,
                       .smap_y_corner - prod$nrow * res_m, .smap_y_corner)
    r
  }
  native <- list()
  if (!is.null(am)) native$sm_am <- mk(am)
  if (!is.null(pm)) native$sm_pm <- mk(pm)
  if (!is.null(am) || !is.null(pm)) {
    native$sm_com <- terra::mean(terra::rast(unname(native)), na.rm = TRUE)
  }
  missing_layers <- setdiff(var_names, names(native))
  if (length(missing_layers) > 0) {
    stop("Layer(s) not available in this file: ", paste(missing_layers, collapse = ", "))
  }
  native <- terra::rast(unname(native[var_names]))
  names(native) <- var_names
  
  # WGS84 target: same rows/cols as the file; top latitude from the projection
  lat_top <- terra::crds(terra::project(
    terra::vect(cbind(0, .smap_y_corner), crs = "EPSG:6933"), "EPSG:4326"))[1, 2]
  template <- terra::rast(nrows = prod$nrow, ncols = prod$ncol, crs = "EPSG:4326",
                          extent = terra::ext(-180, 180, -lat_top, lat_top))
  out <- terra::project(native, template, method = "near")
  names(out) <- var_names
  out
}
