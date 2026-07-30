#' Extract Timestamps from a NetCDF File
#'
#' @description 
#' Extracts and formats time variables from a NetCDF file based on the specific 
#' dataset type (e.g., MODIS, CHIRPS, FLDAS). 
#'
#' @param nc_file Character string. The file path to the NetCDF file.
#' @param type Character string. The type of dataset to determine how the time 
#'   variable is parsed. Supported options are `"modis"`, `"chirps"`, `"fldas_abh"`, 
#'   `"fldas_africa"`, or `"other"`.
#'
#' @return A vector of timestamps. Depending on the `type`, this may be a `Date` 
#'   object, `POSIXct` object, or character string (for `fldas_africa`).
#' 
#' @export
get_nc_timestamps <- function(nc_file, type) {
  
  if (!file.exists(nc_file)) {
    stop("The file '", nc_file, "' does not exist.")
  }
  
  nc_data <- ncdf4::nc_open(nc_file)
  on.exit(ncdf4::nc_close(nc_data), add = TRUE)
  
  var_name <- ifelse("Time" %in% names(nc_data$dim), "Time", "time")
  time_var <- nc_data$dim[[var_name]]$vals
  
  time_units_attr <- ncdf4::ncatt_get(nc_data, var_name, "units")
  time_units <- if (time_units_attr$hasatt) time_units_attr$value else "Unknown/None"
  print(paste("Time units found:", time_units))
  
  if (type == "other") {
    ref_time <- sub(".*since ", "", time_units)
    ref_datetime <- lubridate::ymd(ref_time)
    timestamps <- ref_datetime + lubridate::days(time_var)
    
  } else if (type %in% c("modis", "chirps")) {
    ref_time <- as.Date(sub(".*since ", "", time_units))
    timestamps <- ref_time + time_var
    
  } else if (type == "fldas_africa") {
    
    # Check if the time variable is uninitialized/empty (all zeros)
    if (all(time_var == 0)) {
      
      # Extract the filename
      file_name <- basename(nc_file)
      
      # Use regex to find MonthYear (e.g., "Jan2002") in the filename
      # Looks for 3 letters followed by 4 digits
      date_pattern <- "([A-Za-z]{3})([0-9]{4})"
      
      if (grepl(date_pattern, file_name)) {
        match_info <- regexpr(date_pattern, file_name)
        start_month_str <- regmatches(file_name, match_info)
        
        # Convert "Jan2002" into a proper date (e.g., 2002-01-01)
        start_date <- as.Date(paste0("01", start_month_str), format = "%d%b%Y")
        
        # Generate a sequence of months based on the size of the time dimension
        date_seq <- seq(start_date, by = "month", length.out = length(time_var))
        
        # Format to YYYYMM01
        timestamps <- format(date_seq, "%Y%m%d")
        
      } else {
        stop("Time variable is filled with zeros, and no valid start date (e.g., 'Jan2002') could be found in the filename.")
      }
      
    } else {
      # Fallback just in case you process a file where the author DID populate the values
      timestamps <- paste0(as.character(time_var), "01")
    }
    
  } else {
    stop("Unsupported 'type' provided. Please use 'other', 'modis', 'chirps', or 'fldas_africa'.")
  }
  
  return(timestamps) 
}