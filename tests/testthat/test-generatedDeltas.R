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
  old <- mineSq(8, 1); old$Class <- "mining"; old$featureID <- "mine-old"
  road <- terra::vect(sf::st_sfc(sf::st_linestring(rbind(c(0.5, 9.5), c(9.5, 9.5)))))
  terra::crs(road) <- terra::crs(rr); road$Class <- "roads"; road$featureID <- "road-old"
  dl <- list(mining = list(mining = old), roads = list(roads = road))
  if (withPotential) {
    pot <- mineSq(2, 2, 1); pot$Potential <- 1L
    dl$mining$potentialMining <- pot
  }
  dp <- rbind(
    data.table::data.table(dataName = "mining", dataClass = "potentialMining", disturbanceType = "Generating",
      disturbanceRate = 0.9, disturbanceSize = "1", disturbanceOrigin = "mining", disturbanceEnd = "",
      disturbanceInterval = 1L, resolutionVector = 1),
    data.table::data.table(dataName = "roads", dataClass = "roads", disturbanceType = "Connecting",
      disturbanceRate = NA_real_, disturbanceSize = NA_character_, disturbanceOrigin = "mining",
      disturbanceEnd = "roads", disturbanceInterval = 1L, resolutionVector = 1))
  list(r = rr, sa = saa, dl = dl, dp = dp)
}

runDelta <- function(fx, seed = 1, env = parent.frame()) {
  set.seed(seed)
  # Only the random shape is stubbed (one fixed 1 m2 polygon); marking, routing and merge are live
  fixed <- mineSq(2, 2, 1)
  testthat::local_mocked_bindings(randomStudyArea = function(...) fixed, .package = "SpaDES.tools",
                                  .env = env)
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

mergeDelta <- function(fx, out, time = 2020) {
  suppressWarnings(replaceListFast(disturbanceList = fx$dl, updatedLayersAll = out, currentTime = time,
                                   disturbanceParameters = fx$dp))
}

test_that("one retained old mine and one new mine: one new road, from the new mine only, both rows TRUE", {
  fx <- deltaFixture(withPotential = TRUE)
  out <- runDelta(fx)  # randomStudyArea is stubbed: always one 1 m2 polygon at (2, 2)
  il <- out$individualLayers
  newMine <- il$mining$mining
  newRoad <- il$roads$roads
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
  roads <- merged$roads$roads
  expect_equal(nrow(roads), 2L)
  expect_equal(sum(roads$generatedThisStep), 1L)
  expect_false(roads$generatedThisStep[roads$createdInSimulationTime != 2020])
})

# One scheduled tick as the module runs it: clear the flags, generate, merge, overlay on the cumulative list.
tick <- function(cum, fx, time) {
  cum <- clearGeneratedThisStep(cum)
  fxT <- list(r = fx$r, sa = fx$sa, dp = fx$dp, dl = cum)
  out <- runDelta(fxT)
  delta <- mergeDelta(fxT, out, time)
  for (sec in names(delta)) for (lay in names(delta[[sec]])) cum[[sec]][[lay]] <- delta[[sec]][[lay]]
  cum
}
sameLayer <- function(a, b) {
  expect_equal(nrow(a), nrow(b))
  expect_equal(sum(terra::expanse(a)), sum(terra::expanse(b)))
  expect_equal(terra::geom(a), terra::geom(b))
  expect_equal(a$createdInSimulationTime, b$createdInSimulationTime)
}

test_that("retained layers keep their cumulative rows and timestamps over three no-growth ticks", {
  fx <- deltaFixture(withPotential = TRUE)
  cum <- tick(fx$dl, fx, 2020)                    # growth tick: old mine + new mine
  expect_equal(nrow(cum$mining$mining), 2L)
  noGrowth <- fx; noGrowth$dl$mining$potentialMining <- NULL
  cum$mining$potentialMining <- NULL
  before <- cum$mining$mining
  roadsBefore <- cum$roads$roads
  for (tm in 2021:2023) {
    cum <- tick(cum, noGrowth, tm)
    sameLayer(cum$mining$mining, before)
    sameLayer(cum$roads$roads, roadsBefore)
    expect_false(any(cum$mining$mining$generatedThisStep))
  }
})

test_that("an unflagged incoming vector appends even when the past layer is flagged", {
  fx <- deltaFixture(withPotential = FALSE)
  past <- fx$dl$roads$roads
  past$createdInSimulationTime <- 2011
  past <- setGeneratedThisStep(past, FALSE)            # historical layer carries the flag, all FALSE
  fx$dl$roads$roads <- past
  incoming <- terra::vect(sf::st_sfc(sf::st_linestring(rbind(c(0.5, 8.5), c(9.5, 8.5)))))
  terra::crs(incoming) <- terra::crs(past); incoming$Class <- "roads"   # no flag column, as the raster generator returns
  expect_false("generatedThisStep" %in% names(incoming))
  merged <- mergeDelta(fx, list(individualLayers = list(roads = list(roads = incoming)),
                                seismicLinesFirstYear = NULL), 2021)
  expect_equal(nrow(merged$roads$roads), 2L)
  expect_setequal(merged$roads$roads$createdInSimulationTime, c(2011, 2021))
  expect_false(anyNA(merged$roads$roads$generatedThisStep))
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
  expect_true(is.null(il$roads$roads) || nrow(il$roads$roads) == 0L)  # zero new roads
  # cumulative: the merge keeps the original row and timestamp, no appended copy
  merged <- mergeDelta(fx, out, 2020)
  expect_equal(nrow(merged$mining$mining), 1L)
  expect_equal(sum(terra::expanse(merged$mining$mining)), sum(terra::expanse(fx$dl$mining$mining)))
  expect_equal(terra::geom(merged$mining$mining), terra::geom(fx$dl$mining$mining))
  expect_equal(merged$mining$mining$createdInSimulationTime, 2010)   # the one assigned to an undated past row
  expect_equal(merged$mining$mining$featureID, "mine-old")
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

test_that("the per-year payload has exactly one TRUE row at mining/mining and at roads/roads", {
  fx <- deltaFixture(withPotential = TRUE)
  out <- runDelta(fx)
  # what the module publishes as sim$currentDisturbanceLayer[[paste0("Year", t)]] (Task 4/5 converter input)
  payload <- out$currentDisturbanceLayer
  trueRows <- function(v) v[v$generatedThisStep %in% TRUE, ]
  mines <- trueRows(payload$mining$mining)
  roads <- trueRows(payload$roads$roads)
  expect_equal(nrow(mines), 1L)
  expect_equal(nrow(roads), 1L)
  # no new row carries an existing featureID
  existingIds <- c(fx$dl$mining$mining$featureID, fx$dl$roads$roads$featureID)
  newIds <- c(if ("featureID" %in% names(mines)) mines$featureID, if ("featureID" %in% names(roads)) roads$featureID)
  expect_false(any(newIds %in% existingIds))
  expect_true(all(is.na(newIds)))
  # (Task 4/5 integration owns the converter round trip, disturbanceListToFeatures().)
})

test_that("a prior road does not stay TRUE after a step that generates nothing", {
  fx <- deltaFixture(withPotential = TRUE)
  out1 <- runDelta(fx)
  merged1 <- mergeDelta(fx, out1)
  # the module overlays the returned layers on the cumulative list
  overlay <- function(cum, delta) {
    for (sec in names(delta)) for (lay in names(delta[[sec]])) cum[[sec]][[lay]] <- delta[[sec]][[lay]]
    cum
  }
  cum <- overlay(fx$dl, merged1)
  anyTrue <- function(l) any(unlist(lapply(l, function(sec) lapply(sec, function(v)
    inherits(v, "SpatVector") && "generatedThisStep" %in% names(v) && any(v$generatedThisStep)))))
  expect_true(anyTrue(cum))                       # step 1 left TRUE rows
  # step 2 starts: the generation tick clears the flags of the cumulative list
  cum2 <- clearGeneratedThisStep(cum)
  expect_false(anyTrue(cum2))
  fx2 <- list(r = fx$r, sa = fx$sa, dp = fx$dp, dl = cum2)
  fx2$dl$mining$potentialMining <- NULL           # nothing can be generated
  out2 <- runDelta(fx2)
  expect_true(is.null(out2$individualLayers$roads$roads) ||
                nrow(out2$individualLayers$roads$roads) == 0L)
  cum3 <- overlay(cum2, mergeDelta(fx2, out2))
  expect_false(anyTrue(cum3))
  expect_equal(nrow(cum3$roads$roads), nrow(cum$roads$roads))  # roads untouched
  sameLayer(cum3$mining$mining, cum2$mining$mining)            # retained step: cumulative mines unchanged
})

test_that("a prior raster merges with a logical FALSE flag, never NA", {
  fx <- deltaFixture(withPotential = TRUE)
  out <- runDelta(fx)
  ras <- terra::rasterize(fx$dl$mining$mining, fx$r, field = 1)
  fx$dl$mining$mining <- ras
  merged <- mergeDelta(fx, out)
  m <- merged$mining$mining
  expect_s4_class(m, "SpatVector")
  expect_type(m$generatedThisStep, "logical")
  expect_false(anyNA(m$generatedThisStep))
  expect_equal(sum(m$generatedThisStep), 1L)
  expect_gte(nrow(m), 2L)
})

test_that("clearGeneratedThisStep leaves other layers and the list shape alone", {
  v <- setGeneratedThisStep(mineSq(0, 0), TRUE)
  l <- list(a = list(x = v, y = NULL), b = NULL, c = list(z = 1))
  o <- clearGeneratedThisStep(l)
  expect_identical(names(o), names(l))
  expect_false(any(o$a$x$generatedThisStep))
  expect_equal(o$c$z, 1)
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
