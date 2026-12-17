# Every generated site is a valid polygon. SpaDES.tools::randomStudyArea() draws a random outline that
# now and then crosses itself (about 1 site in 400). Such a site overlapping another one made a later
# dissolve or erase stop with "TopologyException: side location conflict".

validCrs <- "EPSG:3005"
# 1 km2 square with a small ear on its left side, whose outline crosses itself at (-50, 500). The ear's
# outer half (5000 m2) runs the other way round, so the raw outline counts it as negative area.
crossed <- function(x = 0, y = 0) {
  xy <- rbind(c(0, 0), c(1000, 0), c(1000, 1000), c(0, 1000), c(0, 600), c(-100, 400), c(-100, 600),
              c(0, 400), c(0, 0))
  v <- terra::vect(cbind(xy[, 1] + x, xy[, 2] + y), type = "polygons", crs = validCrs)
  v$field <- "1"
  v
}

test_that("repairNewDist() returns one valid feature with all of the enclosed area", {
  expect_false(terra::is.valid(crossed()))
  expect_equal(terra::expanse(crossed(), transform = FALSE), 1000000)
  fixed <- repairNewDist(crossed(), "mining")
  expect_true(all(terra::is.valid(fixed)))
  expect_equal(nrow(fixed), 1)
  expect_identical(terra::geomtype(fixed), "polygons")
  expect_identical(names(fixed), "field")
  expect_equal(terra::expanse(fixed, transform = FALSE), 1010000)
})

test_that("repairNewDist() returns a valid site unchanged", {
  site <- terra::vect(terra::ext(0, 10, 0, 10), crs = validCrs)
  expect_identical(repairNewDist(site, "mining"), site)
})

test_that("generated sites are valid, so that the next step can mask them", {
  testthat::local_mocked_bindings(
    randomStudyArea = function(center, size, ...) crossed(terra::crds(center)[1], terra::crds(center)[2]),
    .package = "SpaDES.tools")
  studyArea <- terra::vect(terra::ext(0, 20000, 0, 20000), crs = validCrs)
  template <- terra::rast(studyArea, resolution = 250, vals = 1)
  potential <- terra::vect(terra::ext(8000, 12000, 8000, 12000), crs = validCrs)
  potential$Potential <- 1
  # 12 sites of 1 km2 on 16 km2: they overlap
  dp <- data.table::data.table(
    dataName = "mining", dataClass = "potentialMining", disturbanceType = "Generating",
    disturbanceRate = 3, disturbanceSize = "1000000", disturbanceOrigin = "mining", disturbanceEnd = "",
    disturbanceInterval = 1L, resolutionVector = 15L)
  step <- function(dl, time, previous) {
    capture.output(suppressMessages(suppressWarnings(out <- generateDisturbancesShp(
      disturbanceParameters = dp, disturbanceList = dl, rasterToMatch = template, studyArea = studyArea,
      fires = NULL, currentTime = time, firstTime = FALSE, growthStepGenerating = 1,
      growthStepEnlargingPolys = 1, growthStepEnlargingLines = 1, currentDisturbanceLayer = previous,
      connectingBlockSize = NULL, disturbanceRateRelatesToBufferedArea = FALSE, outputsFolder = tempdir(),
      seismicLineGrids = 1, checkDisturbancesForBuffer = FALSE, runName = "test_valid",
      useRoadsPackage = FALSE, siteSelectionAsDistributing = character(0), probabilityDisturbance = NULL,
      maskWaterAndMountainsFromLines = FALSE, featuresToAvoid = NULL, altitudeCut = NA_real_,
      clusterDistance = 1000, distanceNewLinesFactor = 1, runClusteringInParallel = FALSE,
      useClusterMethod = FALSE, refinedStructure = FALSE))))
    out
  }
  set.seed(1)
  dl <- list(mining = list(mining = NULL, potentialMining = potential))
  first <- step(dl, 1, NULL)
  mines <- first$individualLayers$mining$mining
  expect_equal(sum(!terra::is.valid(mines)), 0)
  dl$mining$mining <- mines
  expect_no_error(step(dl, 2, first$currentDisturbanceLayer))
})
