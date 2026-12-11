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
#' @keywords internal
validRateIdentity <- function(inputIdentity) {
  is.character(inputIdentity) && length(inputIdentity) > 0L && !anyNA(inputIdentity) &&
    !is.null(names(inputIdentity)) && all(nzchar(names(inputIdentity))) && all(nzchar(inputIdentity))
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
#' mapping. If a prepared input is not (yet) on disk the identity cannot be computed: this returns
#' `NULL` with a message naming the missing part, so that the cache is skipped.
#'
#' @return A named character vector, or `NULL`.
#' @keywords internal
rateInputIdentity <- function(urlNEW, urlOLD, archiveNEW, archiveOLD, targetFileNEW, targetFileOLD,
                              destinationPath, RTM, disturbanceRateRelatesToBufferedArea,
                              maskOutLinesFromPolys, disturbanceDT) {
  prepared <- c(NEW = targetFileNEW, OLD = targetFileOLD)
  allFiles <- list.files(destinationPath, recursive = TRUE, full.names = TRUE)
  sums <- character(0)
  for (i in seq_along(prepared)) {
    stem <- tools::file_path_sans_ext(basename(prepared[[i]]))
    hit <- allFiles[tools::file_path_sans_ext(basename(allFiles)) == stem]
    if (!length(hit)) {
      message("calculateRate: prepared input '", prepared[[i]], "' is not in '", destinationPath,
              "'; the rate cache will be skipped.")
      return(NULL)
    }
    hit <- hit[order(basename(hit))]
    sums[paste0("prepared:", prepared[[i]])] <- digest::digest(
      vapply(hit, function(p) digest::digest(file = p, algo = "xxhash64"), character(1), USE.NAMES = FALSE))
  }
  if (is.null(RTM)) {
    message("calculateRate: no template raster; the rate cache will be skipped.")
    return(NULL)
  }
  nz <- function(x) if (length(x) == 0L || all(is.na(x))) "" else paste(x, collapse = "|")
  out <- c(urlNEW = nz(urlNEW), urlOLD = nz(urlOLD),
           archiveNEW = nz(archiveNEW), archiveOLD = nz(archiveOLD),
           sums,
           template = spatDigest(RTM),
           buffered = as.character(isTRUE(disturbanceRateRelatesToBufferedArea)),
           maskLines = as.character(isTRUE(maskOutLinesFromPolys)),
           classMapping = digest::digest(as.data.frame(disturbanceDT)))
  out[names(out) %in% c("archiveNEW", "archiveOLD", "urlNEW", "urlOLD") & out == ""] <- "none"
  out
}
