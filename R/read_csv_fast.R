#' Read a CSV File Quickly Using data.table
#'
#' @description 
#' A thin wrapper around \code{data.table::fread()} for fast reading of 
#' large CSV files.
#'
#' @param file_path Character. Path to the CSV file.
#'
#' @return A \code{data.table} object containing the contents of the CSV file.
#' 
#' @export
#'
#' @examples
#' \dontrun{
#' df <- read_csv_fast("path/to/large_file.csv")
#' }
read_csv_fast <- function(file_path) {
  
  if (!file.exists(file_path)) {
    stop("The file '", file_path, "' does not exist.")
  }
  
  return(data.table::fread(file_path))
}