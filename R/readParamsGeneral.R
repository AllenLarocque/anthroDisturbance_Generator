#' Read the module's default `disturbanceParameters` table
#'
#' Reads `data/paramsGeneral.csv` as plain data (no code is evaluated) with explicit column
#' types. An empty text field stays `""` (it is not turned into `NA`); only the literal `NA`
#' is missing. `disturbanceRate` is read as logical because the shipped table holds only
#' missing rates (they are filled in later by `calculateRate()`); this keeps the table
#' identical to the one the module has always loaded.
#'
#' @param file Path to the CSV file.
#' @return A `data.table`.
#' @keywords internal
readDisturbanceParametersCsv <- function(file) {
  colClasses <- c(dataName = "character", dataClass = "character", disturbanceType = "character",
                  disturbanceRate = "logical", disturbanceSize = "character",
                  disturbanceOrigin = "character", disturbanceEnd = "character",
                  disturbanceInterval = "integer", resolutionVector = "integer")
  hdr <- names(utils::read.csv(file, nrows = 0L, check.names = FALSE))
  if (!identical(hdr, names(colClasses))) {
    stop("'", file, "' has columns (", paste(hdr, collapse = ", "), ") but expected (",
         paste(names(colClasses), collapse = ", "), ").", call. = FALSE)
  }
  data.table::data.table(utils::read.csv(file, colClasses = colClasses, na.strings = "NA",
                                         stringsAsFactors = FALSE, check.names = FALSE))
}
