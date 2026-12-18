replaceListFast <- function(disturbanceList,
                            updatedLayersAll,
                            currentTime,
                            disturbanceParameters) {
  
  updatedLayers <- updatedLayersAll$individualLayers
  # A layer without a sector name would be dropped by the matching below
  checkOuterKeys(updatedLayers, "replaceListFast (updatedLayersAll$individualLayers)")
  correctMatching <- match(names(updatedLayers), names(disturbanceList))
  # A sector that is not in the disturbance list would be dropped by the matching, and its layers lost
  unknown <- unique(names(updatedLayers)[is.na(correctMatching) &
                                           !vapply(updatedLayers, function(x) is.null(unlist(x)), logical(1))])
  if (length(unknown) > 0L) {
    stop("replaceListFast: unknown sector(s) ", paste0("'", unknown, "'", collapse = ", "),
         " in the updated layers; the known sectors are ",
         paste0("'", names(disturbanceList), "'", collapse = ", "), ".", call. = FALSE)
  }
  cleanedNames <- names(disturbanceList)[unique(sort(correctMatching))]
  externalLays <- lapply(unique(sort(correctMatching)), function(INDEX) {
    safeRbind <- function(lhs, rhs, contextTag) {
      tryCatch(
        rbind(lhs, rhs),
        error = function(e) {
          lhsGeom <- tryCatch(paste(unique(terra::geomtype(lhs)), collapse = "/"), error = function(...) "NA")
          rhsGeom <- tryCatch(paste(unique(terra::geomtype(rhs)), collapse = "/"), error = function(...) "NA")
          lhsClass <- paste(class(lhs), collapse = "/")
          rhsClass <- paste(class(rhs), collapse = "/")
          debugDir <- file.path(normalizePath(".", winslash = "/", mustWork = FALSE), "scratch", "debug")
          dir.create(debugDir, showWarnings = FALSE, recursive = TRUE)
          dumpPath <- file.path(debugDir, paste0("replaceFail_", contextTag, ".rds"))
          dumpObj <- list(lhs = lhs, rhs = rhs, lhsGeom = lhsGeom, rhsGeom = rhsGeom,
                          lhsClass = lhsClass, rhsClass = rhsClass, error = conditionMessage(e))
          saveRDS(dumpObj, dumpPath)
          message("replaceListFast: rbind failed in context ", contextTag,
                  "; lhs geom=", lhsGeom, " rhs geom=", rhsGeom,
                  "; lhs class=", lhsClass, " rhs class=", rhsClass,
                  "; dump=", dumpPath, "; error=", conditionMessage(e))
          stop(e)
        }
      )
    }
    alignEmptyGeom <- function(vec, template) {
      if (!inherits(vec, "SpatVector")) return(vec)
      if (!inherits(template, "SpatVector")) return(vec)
      if (nrow(vec) == 0 && nrow(template) > 0) {
        vec <- template[0, ]
      }
      vec
    }
    Sector <- names(disturbanceList)[INDEX]
    updatedLayerIndex <- which(correctMatching == INDEX)
    # Each sector might have more than one disturbance type. We don't need to
    # aggregate them, just rbind. We can put a time marker on the past (if they don't have)
    # and new layers: createdInSimulationTime
    # Get all potential names. Will be used internally and externally in the lapply
    potentialLayName <- names(disturbanceList[[Sector]])[grepl(x = names(disturbanceList[[Sector]]),
                                                               pattern = "potential", ignore.case = TRUE)]
    # Layers available for updates
    upToDate <- updatedLayers[updatedLayerIndex]
    # As I have repeated names (i.e., for
    # energy I have 2 layers named Energy, one for windTurbines and one for powerLines), I need a
    # more specific approach to select the layers. Just referencing to the Sector leaves the second
    # one out.
    if (is.null(unlist(upToDate, use.names = FALSE))) {
      # layName <- names(upToDate)
      # # Currently disturbed NULL
      # unified <- disturbanceList[[Sector]][[layName]]
      return(NULL)
    } else {
      names(upToDate) <- NULL # We need to remove the SECTOR names and unlist in case these two lists repeat the names.
      upToDate <- unlist(upToDate)
      # Merge the updated lists with the current disturbance ones:
      if (is.null(names(upToDate))) {
        stop("replaceListFast: names(upToDate) for SECTOR = ", Sector, " is NULL. The updated layers ",
             "of a sector must be named; cannot merge them with the current disturbances.", call. = FALSE)
      }
      # Repeated sector entries are combined here: their class names must be complete and unique
      checkClassKeys(names(upToDate), Sector)
      internalLays <- lapply(names(upToDate), function(layName) {
        # Updated disturbances
        currDist <- upToDate[[layName]]
        if (all(!is.null(currDist),
                !"createdInSimulationTime" %in% names(currDist),
                is(currDist, "SpatVector"))) {
          currDist[["createdInSimulationTime"]] <- rep(currentTime, nrow(currDist)) # rep(): terra errors on 0-row SpatVector with a scalar
        }
        # The only problem is then the ones that are enlarging. We need to pass the table here too to detect
        # which ones need to just be replaced. In the current version of the module, this is the case of
        # settlements. So here we would look for any "enlarged and just replace if it is"
        # If an enlarging, replace and move on
        shouldReplace <- disturbanceParameters[dataName == Sector &
                                                 disturbanceOrigin == layName &
                                                 disturbanceEnd == "",
                                                 disturbanceType] == "Enlarging"
        onlyReplace <- isTRUE(shouldReplace)
        if (onlyReplace) {
          message(paste0("Disturbance layer ", layName, " for ", Sector, " is of type Enlarging. ",
                         "This means it contains previous disturbances and can just replace the",
                         " previous layer."))
          return(currDist)
        }
        # === EARLIER CLASS VALIDATION ===
        validClasses <- c("SpatVector", "SpatRaster", "RasterLayer")
        # Currently disturbed
        if (all(Sector == "oilGas",
                layName == "seismicLines",
                !is.null(updatedLayersAll$seismicLinesFirstYear))) {
          pastDist <- updatedLayersAll$seismicLinesFirstYear
        } else {
          pastDist <- disturbanceList[[INDEX]][[layName]]
        }
        # Validate both objects before any processing
        if (!is.null(pastDist)) {
          if (!inherits(pastDist, validClasses)) {
            stop("pastDist for '", Sector, "::", layName, "' is invalid class: ",
                 paste(class(pastDist), collapse = ", "))
          }
        }
        if (!is.null(currDist)) {
          if (!inherits(currDist, validClasses)) {
            stop("currDist for '", Sector, "::", layName, "' is invalid class: ",
                 paste(class(currDist), collapse = ", "))
          }
        }
        if (all(!is.null(pastDist),
                !"createdInSimulationTime" %in% names(pastDist),
                is(pastDist, "SpatVector"))) {
          pastDist[["createdInSimulationTime"]] <- rep(currentTime - 10, nrow(pastDist))
        }
        # Rows from earlier steps are never generated deltas; both sides carry the column when either does
        # Did the incoming layer itself carry the flag? Decided before alignment, which adds the
        # column to an unflagged layer (all FALSE) and must not make it look retained.
        currCarriedFlag <- inherits(currDist, "SpatVector") && "generatedThisStep" %in% names(currDist)
        flagged <- alignGeneratedThisStep(pastDist, currDist)
        pastDist <- flagged$past
        currDist <- flagged$curr
        # An incoming layer that carries the flag with rows not TRUE is a retained copy of an existing
        # layer (the vector generator returns it when nothing was generated): it holds no new features,
        # so only its TRUE rows are appended and the cumulative layer keeps its original rows and
        # timestamps. An incoming layer without the flag (e.g. the raster generator's roads) appends
        # whole, as before.
        if (!is.null(pastDist) && currCarriedFlag && inherits(currDist, "SpatVector")) {
          currDist <- currDist[currDist[["generatedThisStep"]][[1]] %in% TRUE, ]
          if (nrow(currDist) == 0L) currDist <- NULL
        }
        classPast <- class(pastDist)
        classCurr <- class(currDist)
        if (any(is.null(pastDist),
                is.null(currDist))) { # If one is missing, just return the other
          unified <- c(pastDist, currDist)[[1]]
        } else { # Need to merge them!
          # === Harmonize any rasters to vectors, then rbind, then add Class ===
          rasterClasses <- c("RasterLayer", "SpatRaster")
          if (any(classPast %in% rasterClasses) || any(classCurr %in% rasterClasses)) {
            # Convert both sides that are rasters into polygons
            if (classPast %in% c("RasterLayer", "SpatRaster")) {
              pastDist <- as.polygons(pastDist)
              # preserve time stamp if missing
              if (!"createdInSimulationTime" %in% names(pastDist)) {
                pastDist[["createdInSimulationTime"]] <- rep(currentTime - 10, nrow(pastDist))
              }
            }
            if (classCurr %in% c("RasterLayer", "SpatRaster")) {
              currDist <- as.polygons(currDist)
              if (!"createdInSimulationTime" %in% names(currDist)) {
                currDist[["createdInSimulationTime"]] <- rep(currentTime, nrow(currDist)) # rep(): terra errors on 0-row SpatVector with a scalar
              }
            }
            # A converted raster has no flag column yet: align again so no row gets NA
            flagged <- alignGeneratedThisStep(pastDist, currDist)
            pastDist <- flagged$past
            currDist <- flagged$curr
            wid <- 0.0000000003
            if (nrow(pastDist) > 0 && !all(terra::geomtype(pastDist) == "polygons")) {
              pastDistBuf <- terra::buffer(pastDist, width = wid)
              while (any(is.na(as.vector(terra::ext(pastDistBuf))))) {
                wid <- wid + wid
                pastDistBuf <- terra::buffer(pastDist, width = wid)
              }
              pastDist <- pastDistBuf
            }
            if (nrow(currDist) > 0 && !all(terra::geomtype(currDist) == "polygons")) {
              currDistBuf <- terra::buffer(currDist, width = wid)
              while (any(is.na(as.vector(terra::ext(currDistBuf))))) {
                wid <- wid + wid
                currDistBuf <- terra::buffer(currDist, width = wid)
              }
              currDist <- currDistBuf
            }
            pastDist <- alignEmptyGeom(pastDist, currDist)
            currDist <- alignEmptyGeom(currDist, pastDist)
            contextTag <- paste0(Sector, "_", layName, "_classAdjust")
            unified <- safeRbind(pastDist, currDist, contextTag)
          } else {
            # Objects share the same class and vectors
          pastGeomTypes <- tryCatch(unique(terra::geomtype(pastDist)), error = function(...) character(0))
          currGeomTypes <- tryCatch(unique(terra::geomtype(currDist)), error = function(...) character(0))
            if (!setequal(pastGeomTypes, currGeomTypes)) {
              # Try buffering non-polygon geometries to polygons so rbind can succeed
              wid <- 0.0000000003
              if (nrow(pastDist) > 0 && !all(terra::geomtype(pastDist) == "polygons")) {
                pastDistBuf <- terra::buffer(pastDist, width = wid)
                while (any(is.na(as.vector(terra::ext(pastDistBuf))))) {
                  message("Minimum buffering size current disturbances (", wid, ") failed. Increasing buffering size...")
                  wid <- wid + wid
                  pastDistBuf <- terra::buffer(pastDist, width = wid)
                }
                pastDist <- pastDistBuf
              }
              if (nrow(currDist) > 0 && !all(terra::geomtype(currDist) == "polygons")) {
                currDistBuf <- terra::buffer(currDist, width = wid)
                while (any(is.na(as.vector(terra::ext(currDistBuf))))) {
                  message("Minimum buffering size for past disturbances (", wid, ") failed. Increasing buffering size...")
                  wid <- wid + wid
                  currDistBuf <- terra::buffer(currDist, width = wid)
                }
                currDist <- currDistBuf
              }
              pastGeomTypes <- tryCatch(unique(terra::geomtype(pastDist)), error = function(...) character(0))
              currGeomTypes <- tryCatch(unique(terra::geomtype(currDist)), error = function(...) character(0))
            }
            pastDist <- alignEmptyGeom(pastDist, currDist)
            currDist <- alignEmptyGeom(currDist, pastDist)
            tictoc::tic(paste0("Elapsed time for merging ", layName, " (", Sector, ")"))
            message(
              "replaceListFast merging sector ", Sector, " layer ", layName,
              "; past geom types=", paste(pastGeomTypes, collapse = "/"),
              ", curr geom types=", paste(currGeomTypes, collapse = "/"),
              "; past nrow=", if (is.null(pastDist)) NA_integer_ else nrow(pastDist),
              ", curr nrow=", if (is.null(currDist)) NA_integer_ else nrow(currDist)
            )
          contextTag <- paste0(Sector, "_", layName, "_geomMatch")
          unified <- safeRbind(pastDist, currDist, contextTag)
            # But that is not a problem per se. In fact, we might want to see all geometries!
            if (!"Class" %in% names(currDist)) {
              if ("Class" %in% names(pastDist)) {
                unified[["Class"]] <- as.character(unique(pastDist[["Class"]]))
              } else {
                unified[["Class"]] <- layName
              }
            }
            tictoc::toc()
          }
        }
        if (!is.null(unified) && inherits(unified, "SpatVector")) {
          # ensure we can write characters
          if ("Class" %in% names(unified) && !is.character(tryCatch(unified$Class, error = function(...) NA))) {
            # drop then recreate as character
            unified <- unified[, setdiff(names(unified), "Class")]
          }
          if (!"Class" %in% names(unified)) {
            unified[["Class"]] <- layName
          } else {
            unified[["Class"]] <- rep(layName, nrow(unified))
          }
        }
        return(unified)
      })
    }
    # Need to unlist whatever is listed here
    if (length(potentialLayName) > 0) {
      message(paste0("Appending potential layer back to '", Sector, "' sector."))
      # If we have potential Layers, put them in the list with the internal layers
      # a retained potential layer that is also updated is replaced by its update, not repeated
      potentialLayName <- setdiff(potentialLayName, names(upToDate))
      internalLays <- append(disturbanceList[[Sector]][potentialLayName], internalLays)
    }
    internalLays <- unlist(internalLays, use.names = FALSE)
    names(internalLays) <- c(potentialLayName, names(upToDate))
    checkClassKeys(names(internalLays), Sector)
    return(internalLays)
  })
  names(externalLays) <- cleanedNames
  return(externalLays)
}
