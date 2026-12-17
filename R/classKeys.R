# Checks on the keys of the intermediate disturbance lists: sector (outer) keys, class (inner)
# keys, and the random study area of a new disturbance. Each stops with a message that names
# where it happened, instead of letting a missing or repeated key mis-assign layers silently.

# Every element of `x` needs a nonempty, non-NA name (the sector). A list with no elements is fine.
checkOuterKeys <- function(x, context) {
  if (length(x) == 0L) return(invisible(x))
  nms <- names(x)
  if (is.null(nms) || anyNA(nms) || any(!nzchar(nms))) {
    stop(context, ": every sector of the list needs a name (outer key), but the names are [",
         paste0("'", ifelse(is.na(nms), "NA", nms), "'", collapse = ", "),
         "] for ", length(x), " entries.", call. = FALSE)
  }
  invisible(x)
}

# The class names found in one sector once its (possibly repeated) entries are combined must be
# complete and unique. `classNames` is the names of the combined list.
checkClassKeys <- function(classNames, sector) {
  if (is.null(classNames) || anyNA(classNames) || any(!nzchar(classNames))) {
    stop("Sector '", sector, "': an unnamed layer among its classes [",
         paste0("'", ifelse(is.na(classNames), "NA", classNames), "'", collapse = ", "),
         "]; every layer of a sector needs a class name.", call. = FALSE)
  }
  dup <- unique(classNames[duplicated(classNames)])
  if (length(dup) > 0L) {
    stop("Sector '", sector, "': duplicate class name(s) ", paste0("'", dup, "'", collapse = ", "),
         " after combining its entries; each class may appear once.", call. = FALSE)
  }
  invisible(classNames)
}

# Give the per-class layers of one sector their class names. The layers and the names must pair
# one to one: a mismatch would key layers under the wrong class. All-NULL layers carry no names.
nameClassLayers <- function(layers, classNames, sector) {
  if (is.null(unlist(layers))) return(layers)
  if (length(layers) != length(classNames)) {
    stop("Sector '", sector, "': the number of layers (", length(layers),
         ") does not match the number of class names (", length(classNames), ").", call. = FALSE)
  }
  names(layers) <- classNames
  layers
}

# SpaDES.tools::randomStudyArea() must return a SpatVector with at least one feature.
checkNewDist <- function(newDist, sector, size) {
  if (!inherits(newDist, "SpatVector") || nrow(newDist) == 0L) {
    stop("generateDisturbancesShp: SpaDES.tools::randomStudyArea() did not return a nonempty ",
         "SpatVector for ", sector, " (size = ", size, ").", call. = FALSE)
  }
  newDist
}

# randomStudyArea() draws a random outline, and about 1 in 400 crosses itself. Dissolving or erasing
# such a polygon together with an overlapping one fails ("TopologyException: side location conflict"),
# in a later step. Repair it here, before its area is counted. makeValid() keeps all of the enclosed
# area (a zero-width buffer drops a part of it). A valid site is returned unchanged.
repairNewDist <- function(newDist, sector) {
  if (all(terra::is.valid(newDist))) return(newDist)
  fixed <- terra::makeValid(newDist)
  if (nrow(fixed) != nrow(newDist) || !all(terra::is.valid(fixed)) ||
      !all(terra::geomtype(fixed) == "polygons")) {
    stop("generateDisturbancesShp: a generated site for ", sector, " has an invalid outline that ",
         "terra::makeValid() could not repair.", call. = FALSE)
  }
  fixed
}

# Merge the Connecting results of a sector that has more than one row. Each element of `Connected`
# is named by its sector and holds list(<destination class> = SpatVector) or NULL. Layers are
# bound only within the same destination class, and the class names are kept.
mergeRepeatedConnected <- function(Connected) {
  sectors <- names(Connected)
  repeated <- unique(sectors[duplicated(sectors)])
  if (length(repeated) == 0L) return(Connected)
  single <- Connected[!sectors %in% repeated]
  merged <- lapply(repeated, function(sector) {
    flat <- unlist(unname(Connected[sectors == sector]), recursive = FALSE)
    if (length(flat) == 0L) {
      warning("There is one sector with multiple layers to merge (i.e., ", sector,
              "), but they are all NULL. This has not been extensively tested and might fail!",
              immediate. = TRUE)
      return(stats::setNames(list(NULL), sector))
    }
    nms <- names(flat)
    if (is.null(nms) || anyNA(nms) || any(!nzchar(nms))) {
      stop("Sector '", sector, "': an unnamed Connecting layer among its destination classes; ",
           "every layer needs the class (disturbanceEnd) it connects to.", call. = FALSE)
    }
    classes <- unique(nms)
    stats::setNames(lapply(classes, function(cl) {
      do.call(rbind, unname(flat[nms == cl]))
    }), classes)
  })
  names(merged) <- repeated
  c(single, merged)
}
