# All existing disturbances of `disturbanceList` as one polygon layer without attributes: the area
# where generateDisturbancesShp() does not site new features. `disturbanceList` is cumulative (the
# updatingDisturbanceList event adds each step's features to it), so this holds the input features
# and everything generated so far. Layers with "potential" in their name are left out. `width` is
# the distance by which lines are buffered; points get half of it. NULL when there is nothing.
existingDisturbanceMask <- function(disturbanceList, width) {
  layers <- unlist(unname(lapply(disturbanceList, function(sector) {
    if (is.list(sector)) sector[!grepl("potential", names(sector))]
  })), recursive = FALSE)
  layers <- lapply(layers, function(x) {
    if (inherits(x, "sf")) x <- terra::vect(x)
    if (!inherits(x, "SpatVector") || terra::nrow(x) == 0L) return(NULL)
    x <- switch(terra::geomtype(x)[1],
                lines = terra::buffer(x, width = width),
                points = terra::buffer(x, width = width / 2),
                x)
    sf::st_as_sf(x)[, 0]
  })
  layers <- Filter(function(x) !is.null(x) && nrow(x) > 0L, layers)
  if (length(layers) == 0L) return(NULL)
  terra::vect(do.call(rbind, unname(layers)))
}
