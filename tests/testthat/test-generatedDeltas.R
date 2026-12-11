# Generated deltas (Task 27d). Connecting uses only the features generated in the current step as
# origins. The generator marks them at production (`generatedThisStep`), the retained existing layer is
# marked FALSE, the new roads Connecting creates are TRUE, and the merge keeps the column.

mineSq <- function(x, y, w = 1) {
  v <- terra::vect(sf::st_sfc(sf::st_polygon(list(rbind(c(x, y), c(x + w, y), c(x + w, y + w),
                                                         c(x, y + w), c(x, y))))))
  terra::crs(v) <- "EPSG:3005"; v
}

# 10 m x 10 m study area, one old mine at (8, 1), one road along the top. `withPotential` gives the
# mining potential (so one new mine is generated); without it nothing can be generated and the old mine
# is the retained layer.
deltaFixture <- function(withPotential) {
  rr <- terra::rast(nrows = 10, ncols = 10, xmin = 0, xmax = 10, ymin = 0, ymax = 10, vals = 1)
  terra::crs(rr) <- "EPSG:3005"
  saa <- terra::vect(terra::ext(rr)); terra::crs(saa) <- terra::crs(rr)
  old <- mineSq(8, 1); old$Class <- "mining"
  road <- terra::vect(sf::st_sfc(sf::st_linestring(rbind(c(0.5, 9.5), c(9.5, 9.5)))))
  terra::crs(road) <- terra::crs(rr); road$Class <- "roads"
  dl <- list(mining = list(mining = old), pipelines = list(roads = road))
  if (withPotential) {
    pot <- mineSq(2, 2, 1); pot$Potential <- 1L
    dl$mining$potentialMining <- pot
  }
  dp <- rbind(
    data.table::data.table(dataName = "mining", dataClass = "potentialMining", disturbanceType = "Generating",
      disturbanceRate = 1, disturbanceSize = "1", disturbanceOrigin = "mining", disturbanceEnd = "",
      disturbanceInterval = 1L, resolutionVector = 1),
    data.table::data.table(dataName = "pipelines", dataClass = "roads", disturbanceType = "Connecting",
      disturbanceRate = NA_real_, disturbanceSize = NA_character_, disturbanceOrigin = "mining",
      disturbanceEnd = "roads", disturbanceInterval = 1L, resolutionVector = 1))
  list(r = rr, sa = saa, dl = dl, dp = dp)
}

runDelta <- function(fx, seed = 1) {
  set.seed(seed)
  suppressWarnings(generateDisturbancesShp(
    disturbanceParameters = fx$dp, disturbanceList = fx$dl, rasterToMatch = fx$r, studyArea = fx$sa,
    fires = NULL, currentTime = 2020, firstTime = FALSE, growthStepGenerating = 1,
    growthStepEnlargingPolys = 1, growthStepEnlargingLines = 1, currentDisturbanceLayer = NULL,
    connectingBlockSize = NULL, disturbanceRateRelatesToBufferedArea = FALSE, outputsFolder = tempdir(),
    seismicLineGrids = 10, checkDisturbancesForBuffer = FALSE, runName = "test_delta", useRoadsPackage = FALSE,
    siteSelectionAsDistributing = character(0), probabilityDisturbance = NULL,
    maskWaterAndMountainsFromLines = FALSE, featuresToAvoid = NULL, altitudeCut = NULL, clusterDistance = 1000,
    distanceNewLinesFactor = 1.0, runClusteringInParallel = FALSE, useClusterMethod = FALSE,
    refinedStructure = FALSE))
}

mergeDelta <- function(fx, out) {
  suppressWarnings(replaceListFast(disturbanceList = fx$dl, updatedLayersAll = out, currentTime = 2020,
                                   disturbanceParameters = fx$dp))
}

test_that("one retained old mine and one new mine: one new road, from the new mine only, both rows TRUE", {
  fx <- deltaFixture(withPotential = TRUE)
  # The generator draws a random blob that can come out in several pieces: take the first seed that
  # gives one new mine, so "one new mine" is a fact of the fixture and not an assumption.
  out <- NULL
  for (seed in 1:15) {
    out <- runDelta(fx, seed)
    if (nrow(out$individualLayers$mining$mining) == 1L) break
  }
  il <- out$individualLayers
  newMine <- il$mining$mining
  newRoad <- il$pipelines$roads
  expect_equal(nrow(newMine), 1L)
  expect_true(all(newMine$generatedThisStep))
  expect_equal(nrow(newRoad), 1L)                         # exactly one new road
  expect_true(all(newRoad$generatedThisStep))
  # the road leaves the new mine, not the old one
  oldMine <- sf::st_as_sf(fx$dl$mining$mining)
  expect_true(any(sf::st_intersects(sf::st_as_sf(newRoad), sf::st_as_sf(newMine), sparse = FALSE)))
  expect_false(any(sf::st_intersects(sf::st_as_sf(newRoad), oldMine, sparse = FALSE)))
  # the merge keeps the column: only the new mine and the new road are TRUE, the old rows are FALSE
  merged <- mergeDelta(fx, out)
  mines <- merged$mining$mining
  expect_equal(nrow(mines), 2L)
  expect_equal(sum(mines$generatedThisStep), 1L)
  expect_true(mines$generatedThisStep[mines$createdInSimulationTime == 2020])
  roads <- merged$pipelines$roads
  expect_equal(nrow(roads), 2L)
  expect_equal(sum(roads$generatedThisStep), 1L)
  expect_false(roads$generatedThisStep[roads$createdInSimulationTime != 2020])
})

test_that("zero new mines with an old mine: zero new roads and the retained layer is unchanged", {
  fx <- deltaFixture(withPotential = FALSE)               # no potential: nothing can be generated
  out <- runDelta(fx)
  il <- out$individualLayers
  kept <- il$mining$mining
  expect_equal(nrow(kept), 1L)
  expect_false(any(kept$generatedThisStep))
  expect_equal(terra::geom(kept), terra::geom(fx$dl$mining$mining))     # same geometry
  expect_equal(kept$Class, fx$dl$mining$mining$Class)
  expect_true(is.null(il$pipelines$roads) || nrow(il$pipelines$roads) == 0L)  # zero new roads
})

test_that("generated-delta helpers", {
  v <- mineSq(0, 0); v$a <- 1L
  expect_equal(keepGeneratedThisStep(v), v)                                # no column: unchanged
  expect_equal(nrow(keepGeneratedThisStep(setGeneratedThisStep(v, FALSE))), 0L)
  expect_equal(nrow(keepGeneratedThisStep(setGeneratedThisStep(v, TRUE))), 1L)
  expect_equal(nrow(setGeneratedThisStep(v[0, ], TRUE)), 0L)               # 0-row layer
  al <- alignGeneratedThisStep(setGeneratedThisStep(v, TRUE), v)
  expect_false(any(al$past$generatedThisStep))
  expect_false(any(al$curr$generatedThisStep))
  expect_identical(alignGeneratedThisStep(v, v), list(past = v, curr = v)) # neither flagged: unchanged
})

test_that("both recurring events stay at priority 4 after init and after one step", {
  testthat::skip_if_not_installed("SpaDES.core")
  stopifnot(basename(normalizePath(file.path(testthat::test_path(), "..", ".."))) == "anthroDisturbance_Generator")
  withr::local_options(spades.useRequire = FALSE, spades.moduleCodeChecks = FALSE,
                       Require.install = FALSE, Require.unload = FALSE)
  distList <- createDisturbanceList(crs(r))
  dp <- createDisturbanceParameters(distList)
  dp <- data.table::copy(dp[dataName %in% "settlements"])
  sim <- suppressWarnings(SpaDES.core::simInit(
    times = list(start = 2000, end = 2000),
    params = list(anthroDisturbance_Generator = list(
      generatedDisturbanceAsRaster = FALSE, saveInitialDisturbances = FALSE,
      saveCurrentDisturbances = FALSE, runInterval = 1, .plotInitialTime = NA, .plotInterval = NA,
      growthStepEnlargingPolys = 5, growthStepEnlargingLines = 5, growthStepGenerating = 1,
      disturbanceRateRelatesToBufferedArea = FALSE, seismicLineGrids = 1, useClusterMethod = FALSE,
      runClusteringInParallel = FALSE, useRoadsPackage = FALSE, maskWaterAndMountainsFromLines = FALSE,
      siteSelectionAsDistributing = NA_character_, connectingBlockSize = 50L, outputsFolder = tempdir(),
      runName = "unitQueue", featuresToAvoid = NULL, altitudeCut = Inf, clusterDistance = 10,
      distanceNewLinesFactor = 1, refinedStructure = FALSE, disturbFirstYear = FALSE)),
    modules = "anthroDisturbance_Generator",
    paths = list(modulePath = dirname(normalizePath(file.path(testthat::test_path(), "..", ".."), mustWork = TRUE)), inputPath = tempdir(), outputPath = tempdir()),
    objects = list(studyArea = sa, rasterToMatch = r, DEM = r,
                   rstCurrentBurn = { x <- r; terra::values(x) <- 0; x },
                   disturbanceList = list(settlements = distList$settlements[c("settlements", "potentialSettlements")]),
                   disturbanceParameters = dp,
                   disturbanceDT = data.table::data.table(dataName = "settlements", dataClass = "potentialSettlements")),
    loadPkgs = FALSE))
  recurring <- c("generatingDisturbances", "updatingDisturbanceList")
  queued <- function(s) {
    ev <- as.data.frame(SpaDES.core::events(s))
    ev[ev$eventType %in% recurring, , drop = FALSE]
  }
  afterInit <- suppressWarnings(SpaDES.core::spades(sim, events = "init"))
  q0 <- queued(afterInit)
  expect_setequal(q0$eventType, recurring)
  expect_true(all(q0$eventPriority == 4))
  afterStep <- suppressWarnings(SpaDES.core::spades(afterInit))
  q1 <- queued(afterStep)
  expect_setequal(q1$eventType, recurring)
  expect_true(all(q1$eventTime == 2001))
  expect_true(all(q1$eventPriority == 4))
})
