# Cache keys for the ECCC-derived rate tables (calculateRate / disturbanceInfoFromECCC).
# One helper builds the cache path and is used for every read and every write. A cache entry is
# only used or written when the identity of everything that determines it is known.

#' Content digest of a study area or template (never of the object's pointer)
#'
#' `digest::digest()` of a terra object hashes only an external pointer, so every `SpatVector`
#' (and every `SpatRaster`) gets the same digest. This digests the geometry and CRS (vector) or the
#' grid definition (raster) instead.
#' @param x A `SpatVector`, `SpatRaster`, or anything `digest::digest()` can hash.
#' @return A character digest.
#' @keywords internal
spatDigest <- function(x) {
  if (inherits(x, "SpatVector")) {
    return(digest::digest(list(terra::geom(x, wkt = TRUE), terra::crs(x))))
  }
  if (inherits(x, "SpatRaster")) {
    return(digest::digest(list(dim(x), as.vector(terra::ext(x)), terra::res(x), terra::crs(x))))
  }
  digest::digest(x)
}

#' Is `inputIdentity` a complete identity?
#'
#' It must be a character vector with unique, non-missing, non-empty names and values, holding every
#' component [rateInputIdentity()] produces and at least one prepared-file checksum.
#' @keywords internal
validRateIdentity <- function(inputIdentity) {
  required <- c("urlNEW", "urlOLD", "archiveNEW", "archiveOLD", "template", "buffered", "maskLines",
                "classMapping", "layers")
  is.character(inputIdentity) && length(inputIdentity) > 0L && !anyNA(inputIdentity) &&
    !is.null(names(inputIdentity)) && !anyNA(names(inputIdentity)) && all(nzchar(names(inputIdentity))) &&
    !anyDuplicated(names(inputIdentity)) && all(nzchar(inputIdentity)) &&
    all(required %in% names(inputIdentity)) && any(startsWith(names(inputIdentity), "prepared:"))
}

#' Path of a rate cache file, or `NULL` when no cache may be used
#'
#' The key is `digest(list(diffYears, study area digest, inputIdentity, aggregateSameDisturbances))`.
#' When the identity is missing or incomplete this returns `NULL` (the caller recomputes and does
#' not write); it never falls back to a key without the identity.
#'
#' @param prefix File-name prefix (`"anthropogenicDisturbance_ECCC"` or `"proportionTable_ECCC"`).
#' @param inputIdentity Named character vector from [rateInputIdentity()].
#' @return A file path, or `NULL`.
#' @keywords internal
rateCachePath <- function(destinationPath, prefix, diffYears, studyArea, inputIdentity,
                          aggregateSameDisturbances) {
  if (!validRateIdentity(inputIdentity)) {
    message("calculateRate: the identity of the rate inputs is not available; the rate cache (",
            prefix, ") is neither read nor written and the value is recomputed.")
    return(NULL)
  }
  key <- digest::digest(list(diffYears, spatDigest(studyArea), inputIdentity,
                             isTRUE(aggregateSameDisturbances)))
  file.path(destinationPath, paste0(prefix, "_", diffYears, "_", key, ".csv"))
}

#' Identity of the inputs that determine the ECCC rate tables
#'
#' Computed by the caller before either cache lookup. Includes the source URLs as given, the
#' checksum of every prepared source file (all files sharing the target file's name, e.g. the
#' shapefile sidecars), the digest of the template grid, the buffering and mask flags and the class
#' mapping, plus a content digest of every current (non-potential) disturbance layer, which the
#' ECCC totals add to the newer product. If a prepared input is not (yet) on disk the identity cannot be computed: this returns
#' `NULL` with a message naming the missing part, so that the cache is skipped.
#'
#' @return A named character vector, or `NULL`.
#' @keywords internal
rateInputIdentity <- function(urlNEW, urlOLD, archiveNEW, archiveOLD, targetFileNEW, targetFileOLD,
                              destinationPath, RTM, disturbanceRateRelatesToBufferedArea,
                              maskOutLinesFromPolys, disturbanceDT, disturbanceList) {
  skip <- function(...) { message("calculateRate: ", ..., "; the rate cache will be skipped."); NULL }
  prepared <- c(targetFileNEW, targetFileOLD)
  sums <- character(0)
  for (target in prepared) {
    # the exact file prepInputs() leaves for this target, plus its sidecars (same stem, same folder)
    exact <- file.path(destinationPath, target)
    if (!file.exists(exact) || dir.exists(exact)) return(skip("prepared input '", target, "' is not in '", destinationPath, "'"))
    dir <- dirname(exact); stem <- tools::file_path_sans_ext(basename(exact))
    side <- list.files(dir, full.names = TRUE)
    side <- side[tools::file_path_sans_ext(basename(side)) == stem & !dir.exists(side)]
    side <- side[order(basename(side))]
    dg <- tryCatch(
      digest::digest(list(basename(side),
                          vapply(side, function(p) digest::digest(file = p, algo = "xxhash64"), character(1),
                                 USE.NAMES = FALSE))),
      error = function(e) NULL)
    if (is.null(dg)) return(skip("prepared input '", target, "' cannot be read"))
    sums[paste0("prepared:", target)] <- dg
  }
  if (!length(sums)) return(skip("no prepared input is named"))
  if (is.null(RTM)) return(skip("no template raster"))
  if (!is.list(disturbanceList) || length(disturbanceList) == 0L) return(skip("no current disturbance layers were supplied"))
  layers <- tryCatch({
    nonPot <- anthroDisturbanceUtils::extractNonPotentialLayers(disturbanceList)
    digest::digest(lapply(seq_len(nrow(nonPot)), function(i) {
      list(sector = nonPot$Sector[i], class = nonPot$dataClass[i],
           layer = layerDigest(disturbanceList[[nonPot$Sector[i]]][[nonPot$dataClass[i]]]))
    }))
  }, error = function(e) NULL)
  if (is.null(layers)) return(skip("the current disturbance layers cannot be identified"))
  nz <- function(x) if (length(x) == 0L || all(is.na(x))) "none" else paste(x, collapse = "|")
  c(urlNEW = nz(urlNEW), urlOLD = nz(urlOLD), archiveNEW = nz(archiveNEW), archiveOLD = nz(archiveOLD),
    sums,
    template = digest::digest(list(spatDigest(RTM), if (inherits(RTM, "SpatRaster") && terra::hasValues(RTM)) terra::values(RTM, mat = FALSE))),
    buffered = as.character(isTRUE(disturbanceRateRelatesToBufferedArea)),
    maskLines = as.character(isTRUE(maskOutLinesFromPolys)),
    classMapping = digest::digest(as.data.frame(disturbanceDT)),
    layers = layers)
}

#' Content digest of one current disturbance layer: geometry, CRS and attributes (class labels)
#' @keywords internal
layerDigest <- function(x) {
  if (is.null(x) || length(x) == 0L) return("empty")
  if (inherits(x, "SpatVector")) {
    return(digest::digest(list(terra::geom(x, wkt = TRUE), terra::crs(x), as.data.frame(x))))
  }
  if (inherits(x, "SpatRaster")) return(digest::digest(list(spatDigest(x), terra::values(x, mat = FALSE))))
  digest::digest(x)
}
