#' Read the module's default `disturbanceParameters` table
#'
#' Reads `data/paramsGeneral.csv` as plain data (no code is evaluated) with explicit column
#' types. An empty text field stays `""` (it is not turned into `NA`); only the literal `NA`
#' is missing. `disturbanceRate` is read as numeric (percent, fractions allowed); a column with no
#' value at all is returned as logical `NA`, which keeps the shipped table identical to the one
#' the module has always loaded.
#'
#' @param file Path to the CSV file.
#' @return A `data.table`.
#' @keywords internal
readDisturbanceParametersCsv <- function(file) {
  colClasses <- c(dataName = "character", dataClass = "character", disturbanceType = "character",
                  disturbanceRate = "numeric", disturbanceSize = "character",
                  disturbanceOrigin = "character", disturbanceEnd = "character",
                  disturbanceInterval = "integer", resolutionVector = "integer")
  hdr <- names(utils::read.csv(file, nrows = 0L, check.names = FALSE))
  if (!identical(hdr, names(colClasses))) {
    stop("'", file, "' has columns (", paste(hdr, collapse = ", "), ") but expected (",
         paste(names(colClasses), collapse = ", "), ").", call. = FALSE)
  }
  out <- data.table::data.table(utils::read.csv(file, colClasses = colClasses, na.strings = "NA",
                                                stringsAsFactors = FALSE, check.names = FALSE))
  # an all-missing rate column is logical NA (as the shipped table has always been)
  if (all(is.na(out$disturbanceRate))) out[, disturbanceRate := as.logical(disturbanceRate)]
  out
}
