# The first-year seismic lines are stored in the outputs folder under a file name that holds a digest of
# the study area. digest::digest() of a SpatVector digests the R object around an external pointer and
# never sees the geometry: two areas built the same way get the same digest, so the lines of one area
# were read back for the other, and one area gets a different digest after its data was accessed.

areaCrs <- "EPSG:3005"
area <- function(x0, x1, crs = areaCrs) terra::vect(terra::ext(x0, x1, 0, 100), crs = crs)

test_that("different study areas have different digests", {
  areas <- list(area(0, 100), area(200, 300), area(0, 100.001), area(0, 100, "EPSG:3347"), area(0, 100, "EPSG:3348"),
                rbind(area(0, 50), area(50, 100)))
  expect_equal(anyDuplicated(vapply(areas, studyAreaDigest, character(1))), 0)
})

test_that("one study area has one digest, however it was made, read or used", {
  sa <- area(0, 100)
  ref <- studyAreaDigest(sa)
  expect_match(ref, "^[0-9a-f]+$") # part of a file name
  expect_identical(studyAreaDigest(area(0, 100)), ref)
  invisible(list(nrow(sa), terra::values(sa), terra::expanse(sa), terra::geom(sa), capture.output(print(sa))))
  expect_identical(studyAreaDigest(sa), ref)
  expect_identical(studyAreaDigest(terra::unwrap(terra::wrap(sa))), ref)
  expect_identical(studyAreaDigest(sf::st_as_sf(sa)), ref)
  named <- area(0, 100); named$name <- "only the geometry decides what is cropped"
  expect_identical(studyAreaDigest(named), ref)
  # a saved copy: the CRS text can come back with other labels (ESRI:102002 from a GeoPackage does)
  for (crs in c(areaCrs, "ESRI:102002", "EPSG:3347")) for (ext in c(".gpkg", ".shp")) {
    f <- tempfile(fileext = ext)
    terra::writeVector(area(0, 100, crs), f)
    expect_identical(studyAreaDigest(terra::vect(f)), studyAreaDigest(area(0, 100, crs)), label = paste(crs, ext))
  }
})

test_that("first-year seismic lines of another study area in the same outputs folder are not read", {
  outputs <- tempfile("digest_"); dir.create(outputs)
  lines <- terra::vect("LINESTRING (10 10, 90 90)", crs = areaCrs)
  lines$Class <- "seismicLines"
  store <- function(hash) terra::writeVector(lines, file.path(outputs, paste0("seismicLinesYear2020_", hash, ".shp")))
  # the inputs of a run, always made in the same way
  inputs <- function(x0, x1) {
    sa <- area(x0, x1)
    potential <- area(x0, x1)
    potential$Potential <- 1
    list(sa = sa, potential = potential, template = terra::rast(terra::ext(x0, x1, 0, 100), resolution = 10,
                                                                crs = areaCrs, vals = 1))
  }
  firstYearLines <- function(x) {
    dp <- data.table::data.table(
      dataName = "mining", dataClass = "potentialMining", disturbanceType = "Generating", disturbanceRate = 1,
      disturbanceSize = "10", disturbanceOrigin = "mining", disturbanceEnd = "", disturbanceInterval = 1L,
      resolutionVector = 15L)
    capture.output(suppressMessages(suppressWarnings(out <- generateDisturbancesShp(
      disturbanceParameters = dp, disturbanceList = list(mining = list(mining = NULL, potentialMining = x$potential)),
      rasterToMatch = x$template, studyArea = x$sa, fires = NULL,
      currentTime = 2020, firstTime = TRUE, growthStepGenerating = 1, growthStepEnlargingPolys = 1,
      growthStepEnlargingLines = 1, currentDisturbanceLayer = NULL, connectingBlockSize = NULL,
      disturbanceRateRelatesToBufferedArea = FALSE, outputsFolder = outputs, seismicLineGrids = 1,
      checkDisturbancesForBuffer = FALSE, runName = "test_digest", useRoadsPackage = FALSE,
      siteSelectionAsDistributing = character(0), probabilityDisturbance = NULL,
      maskWaterAndMountainsFromLines = FALSE, featuresToAvoid = NULL, altitudeCut = NA_real_,
      clusterDistance = 1000, distanceNewLinesFactor = 1, runClusteringInParallel = FALSE,
      useClusterMethod = FALSE, refinedStructure = FALSE))))
    out$seismicLinesFirstYear
  }
  # the name under which a run for the first area used to store its lines
  store(digest::digest(inputs(0, 100)$sa))
  expect_null(firstYearLines(inputs(200, 300)))
  store(studyAreaDigest(area(0, 100)))
  expect_null(firstYearLines(inputs(200, 300)))
  expect_equal(nrow(firstYearLines(inputs(0, 100))), 1)
})
