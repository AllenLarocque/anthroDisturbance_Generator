## Keys of the intermediate disturbance lists: outer keys (sectors) must all be named, class keys
## inside a sector must be named and unique once repeated sector entries are combined, a class
## list that does not match its names stops, and a missing random study area stops clearly.

distList  <- createDisturbanceList()
distParam <- createDisturbanceParameters(distList)
updAll    <- createUpdatedLayersAll()

pt <- function(x, y) {
  v <- terra::vect(sf::st_sfc(sf::st_point(c(x, y))))
  terra::crs(v) <- terra::crs(r)
  v
}
ln <- function() {
  v <- terra::vect(sf::st_sfc(sf::st_linestring(rbind(c(1, 5), c(2, 5)))))
  terra::crs(v) <- terra::crs(r)
  v
}

## Both rows Enlarging with an empty end (replace) so the test is about keys, not geometry
distParamPipes <- data.table::rbindlist(list(
  distParam,
  data.table::data.table(dataName = "pipelines", dataClass = c("roads", "pipelines"),
                         disturbanceType = "Enlarging", disturbanceRate = 0.1,
                         disturbanceSize = NA_character_,
                         disturbanceOrigin = c("roads", "pipelines"), disturbanceEnd = "",
                         disturbanceInterval = 1L, resolutionVector = .DEFAULT_RESOLUTION)
), fill = TRUE)

withLayers <- function(layers) {
  u <- updAll
  u$individualLayers <- layers
  u
}
run <- function(layers) {
  replaceListFast(disturbanceList = distList, updatedLayersAll = withLayers(layers),
                  currentTime = 42L, disturbanceParameters = distParamPipes)
}

test_that("repeated sector entries with different classes keep both classes under their names", {
  out <- run(list(pipelines = list(pipelines = pt(2, 2)), pipelines = list(roads = ln())))
  expect_true(all(c("pipelines", "roads") %in% names(out$pipelines)))
  expect_equal(sum(names(out$pipelines) == "roads"), 1L)
  expect_equal(sum(names(out$pipelines) == "pipelines"), 1L)
  expect_s4_class(out$pipelines$roads, "SpatVector")
  expect_equal(geomtype(out$pipelines$roads), "lines")
  expect_equal(geomtype(out$pipelines$pipelines), "points")
})

test_that("the same class in two repeated sector entries stops with a duplicate-class error", {
  expect_error(run(list(pipelines = list(roads = ln()), pipelines = list(roads = ln()))),
               "duplicate class")
})

test_that("an unnamed layer among named siblings of a sector stops", {
  expect_error(run(list(pipelines = list(roads = ln(), pt(2, 2)))), "unnamed")
  expect_error(run(list(pipelines = list(roads = ln()), pipelines = list(pt(2, 2)))), "unnamed")
})

test_that("an updated layer list with a missing outer key stops before mapping", {
  expect_error(run(setNames(list(list(roads = ln()), list(pipelines = pt(2, 2))),
                            c("pipelines", ""))), "outer key")
  expect_error(run(unname(list(list(roads = ln())))), "outer key")
})

test_that("checkOuterKeys accepts complete keys and rejects NULL, empty and NA", {
  expect_silent(checkOuterKeys(list(a = 1, b = 2), "ctx"))
  expect_error(checkOuterKeys(list(1, 2), "ctx"), "ctx.*outer key")
  expect_error(checkOuterKeys(setNames(list(1, 2), c("a", "")), "ctx"), "outer key")
  expect_error(checkOuterKeys(setNames(list(1, 2), c("a", NA)), "ctx"), "outer key")
  expect_silent(checkOuterKeys(list(), "ctx"))
})

test_that("nameClassLayers names the layers, and stops when counts differ", {
  lays <- list(1, NULL, 3)
  expect_equal(names(nameClassLayers(lays, c("x", "y", "z"), "sector")), c("x", "y", "z"))
  expect_error(nameClassLayers(lays, c("x", "y"), "sector"), "sector.*does not match")
  expect_error(nameClassLayers(lays, NULL, "sector"), "does not match")
  ## all-NULL layers need no names
  expect_equal(nameClassLayers(list(NULL, NULL), NULL, "sector"), list(NULL, NULL))
})

test_that("checkNewDist accepts a nonempty SpatVector (one or several features)", {
  one  <- pt(2, 2)
  many <- rbind(pt(1, 1), pt(3, 3))
  expect_identical(checkNewDist(one, "Energy", 10), one)
  expect_identical(checkNewDist(many, "Energy", 10), many)   # is.na() on this errors
})

test_that("checkNewDist stops on NA, NULL, a non-SpatVector and a zero-row SpatVector", {
  for (bad in list(NA, NULL, 1, pt(1, 1)[0, ])) {
    expect_error(checkNewDist(bad, "Energy", 10), "randomStudyArea.*Energy")
  }
})

test_that("an unknown sector with layers stops, naming it and the known sectors", {
  layers <- list(pipelines = list(roads = ln()), sectorX = list(layerX = pt(2, 2)))
  expect_error(run(layers), "sectorX.*known sectors.*pipelines")
  ## a known update beside it must not conceal the loss
  expect_error(run(list(sectorX = list(layerX = pt(2, 2)), pipelines = list(roads = ln()))),
               "unknown sector.*sectorX")
})

test_that("an update to a retained potential class gives one key holding the updated layer", {
  old <- distList$pipelines$potentialPipelines
  out <- run(list(pipelines = list(potentialPipelines = ln())))
  expect_equal(sum(names(out$pipelines) == "potentialPipelines"), 1L)
  expect_gt(nrow(out$pipelines$potentialPipelines), nrow(old))
  expect_equal(anyDuplicated(names(out$pipelines)), 0L)
})

## --- production path: repeated Connecting rows keep their destination class names ---------------
connFixture <- function(extraRows, extraLayers = list()) {
  rr <- terra::rast(nrows = 10, ncols = 10, xmin = 0, xmax = 10, ymin = 0, ymax = 10, vals = 1)
  terra::crs(rr) <- "EPSG:3005"
  saa <- terra::vect(terra::ext(rr)); terra::crs(saa) <- terra::crs(rr)
  dl <- createDisturbanceList(crs = terra::crs(rr))
  dl$mining$mining <- NULL
  big <- sf::st_polygon(list(rbind(c(2,2), c(6,2), c(6,6), c(2,6), c(2,2))))
  dl$mining$potentialMining <- terra::vect(sf::st_sfc(big)); terra::crs(dl$mining$potentialMining) <- terra::crs(rr)
  dl$mining$potentialMining$Potential <- 1L
  dl$mining$potentialMining <- dl$mining$potentialMining[, "Potential"]
  mk <- function(x, cl) {
    v <- terra::vect(sf::st_sfc(sf::st_linestring(rbind(c(x, 8), c(x, 2)))))
    terra::crs(v) <- terra::crs(rr); v$Class <- cl; v
  }
  dl$pipelines$roads <- mk(8, "roads")
  if (length(extraLayers)) dl$pipelines$otherRoads <- mk(9, "otherRoads")
  gen <- data.table::data.table(dataName = "mining", dataClass = "potentialMining",
    disturbanceType = "Generating", disturbanceRate = 2, disturbanceSize = "1",
    disturbanceOrigin = "mining", disturbanceEnd = "", disturbanceInterval = 1L, resolutionVector = 1)
  conn <- function(end) data.table::data.table(dataName = "pipelines", dataClass = end,
    disturbanceType = "Connecting", disturbanceRate = NA_real_, disturbanceSize = NA_character_,
    disturbanceOrigin = "mining", disturbanceEnd = end, disturbanceInterval = 1L, resolutionVector = 1)
  dp <- do.call(rbind, c(list(gen), lapply(extraRows, conn)))
  out <- suppressWarnings(generateDisturbancesShp(
    disturbanceParameters = dp, disturbanceList = dl, rasterToMatch = rr, studyArea = saa,
    fires = NULL, currentTime = 2020, firstTime = FALSE, growthStepGenerating = 1,
    growthStepEnlargingPolys = 1, growthStepEnlargingLines = 1, currentDisturbanceLayer = NULL,
    connectingBlockSize = NULL, disturbanceRateRelatesToBufferedArea = FALSE,
    outputsFolder = tempdir(), seismicLineGrids = 10, checkDisturbancesForBuffer = FALSE,
    runName = "test_run", useRoadsPackage = FALSE, siteSelectionAsDistributing = character(0),
    probabilityDisturbance = NULL, maskWaterAndMountainsFromLines = FALSE, featuresToAvoid = NULL,
    altitudeCut = NULL, clusterDistance = 1000, distanceNewLinesFactor = 1.0,
    runClusteringInParallel = FALSE, useClusterMethod = FALSE, refinedStructure = FALSE))
  out$individualLayers
}

test_that("one Connecting destination keeps its class name (control)", {
  il <- connFixture("roads")
  expect_true("roads" %in% names(il$pipelines))
})

test_that("two Connecting destinations in one sector keep their own class names", {
  il <- connFixture(c("roads", "otherRoads"), extraLayers = TRUE)
  expect_true(all(c("roads", "otherRoads") %in% names(il$pipelines)))
  expect_false("pipelines" %in% names(il$pipelines))
  expect_equal(anyDuplicated(names(il$pipelines)), 0L)
})

test_that("two rows with the same Connecting destination are bound into one class", {
  il <- connFixture(c("roads", "roads"))
  expect_equal(sum(names(il$pipelines) == "roads"), 1L)
  expect_gt(nrow(il$pipelines$roads), 0L)
})

test_that("mergeRepeatedConnected groups by class within the repeated sector", {
  a <- list(roads = ln()); b <- list(otherRoads = pt(1, 1)); c2 <- list(roads = ln())
  out <- mergeRepeatedConnected(list(pipelines = a, pipelines = b, pipelines = c2, mining = list(m = pt(1, 1))))
  expect_setequal(names(out), c("mining", "pipelines"))
  expect_setequal(names(out$pipelines), c("roads", "otherRoads"))
  expect_equal(nrow(out$pipelines$roads), 2L)
  expect_error(mergeRepeatedConnected(list(pipelines = list(ln()), pipelines = list(roads = ln()))),
               "unnamed")
})
