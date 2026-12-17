# All existing disturbances of `disturbanceList` as one polygon layer without attributes: the area
# where generateDisturbancesShp() does not site new features. `disturbanceList` is cumulative (the
# updatingDisturbanceList event adds each step's features to it), so this holds the input features
# and everything generated so far. Layers with "potential" in their name, in any case, are left out.
# `width` is the distance by which lines are buffered; points get half of it. Layers in another CRS
# are projected to `crs`. NULL when there is nothing.
existingDisturbanceMask <- function(disturbanceList, width, crs) {
  layers <- unlist(unname(lapply(disturbanceList, function(sector) {
    if (is.list(sector)) sector[!grepl("potential", names(sector), ignore.case = TRUE)]
  })), recursive = FALSE)
  layers <- lapply(layers, function(x) {
    if (inherits(x, "sf")) x <- terra::vect(x)
    if (!inherits(x, "SpatVector") || terra::nrow(x) == 0L) return(NULL)
    if (nzchar(terra::crs(x)) && !terra::same.crs(x, crs)) x <- terra::project(x, crs)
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
