# New Generating features are sited on potential that is free of EVERY existing feature, in every step.
# Regression: from the second step on, only the features made in the previous step were masked, so new
# sites were placed on the input features and on older generated ones. And where the best potential was
# completely disturbed, the siting fell back to that potential without the mask.

maskCrs <- "EPSG:3005"
box <- function(x0, y0, x1, y1, ...) {
  v <- terra::vect(terra::ext(x0, x1, y0, y1), crs = maskCrs)
  for (nm in names(list(...))) v[[nm]] <- list(...)[[nm]]
  v
}
maskStudyArea <- box(0, 0, 20000, 20000)
maskTemplate <- terra::rast(maskStudyArea, resolution = 250, vals = 1)

# 100 m2 sites: a site's centroid is within a few metres of the sampled point that the mask governs
maskDP <- data.table::data.table(
  dataName = "mining", dataClass = "potentialMining", disturbanceType = "Generating",
  disturbanceRate = 100 * 1500 / 4e8, disturbanceSize = "100", disturbanceOrigin = "mining",
  disturbanceEnd = "", disturbanceInterval = 1L, resolutionVector = 15L)

generate <- function(disturbanceList, time, previous = NULL, distributing = character(0), weights = NULL,
                     grids = 1) {
  capture.output(out <- generateDisturbancesShp(
    disturbanceParameters = maskDP, disturbanceList = disturbanceList, rasterToMatch = maskTemplate,
    studyArea = maskStudyArea, fires = NULL, currentTime = time, firstTime = FALSE,
    growthStepGenerating = 1, growthStepEnlargingPolys = 1, growthStepEnlargingLines = 1,
    currentDisturbanceLayer = previous, connectingBlockSize = NULL,
    disturbanceRateRelatesToBufferedArea = FALSE, outputsFolder = tempdir(),
    seismicLineGrids = grids, checkDisturbancesForBuffer = FALSE, runName = "test_mask",
    useRoadsPackage = FALSE, siteSelectionAsDistributing = distributing,
    probabilityDisturbance = weights, maskWaterAndMountainsFromLines = FALSE, featuresToAvoid = NULL,
    altitudeCut = NA_real_, clusterDistance = 1000, distanceNewLinesFactor = 1,
    runClusteringInParallel = FALSE, useClusterMethod = FALSE, refinedStructure = FALSE))
  out
}
# As the module's updatingDisturbanceList event does
merged <- function(disturbanceList, out, time) {
  delta <- replaceListFast(disturbanceList, out, time, maskDP)
  for (sector in names(delta)) for (layer in names(delta[[sector]]))
    disturbanceList[[sector]][[layer]] <- delta[[sector]][[layer]]
  disturbanceList
}
nInside <- function(sites, feature, margin = 20) {
  sum(terra::relate(terra::centroids(sites), terra::buffer(feature, -margin), "within"))
}

test_that("input features stay masked in every step, not only in the first", {
  set.seed(1)
  old <- box(8000, 8000, 10000, 12000, Class = "mining") # the left half of the potential
  oldRoad <- terra::vect("LINESTRING (11000 8000, 11000 12000)", crs = maskCrs)
  oldRoad$Class <- "roads"
  dl <- list(mining = list(mining = old,
                           potentialMining = box(8000, 8000, 12000, 12000, Potential = 1)),
             roads = list(roads = oldRoad))
  previous <- NULL
  for (time in 1:3) {
    out <- suppressMessages(generate(dl, time, previous))
    mines <- out$individualLayers$mining$mining
    expect_gte(nrow(mines), 10L)
    expect_equal(nInside(mines, old), 0L, label = paste("new mines on the old mine in step", time))
    previous <- out$currentDisturbanceLayer
    dl <- suppressMessages(merged(dl, out, time))
  }
})

test_that("where the best potential is completely disturbed, siting moves to the next best that is free", {
  set.seed(2)
  # Ranks 4 and 3 are covered; only rank 2 is free. Two covered ranks in a row add no free area.
  potential <- rbind(box(0, 0, 2000, 2000, Potential = 4), box(4000, 0, 6000, 2000, Potential = 3),
                     box(8000, 0, 10000, 2000, Potential = 2))
  old <- rbind(box(0, 0, 2000, 2000, Class = "mining"), box(4000, 0, 6000, 2000, Class = "mining"))
  mines <- suppressMessages(generate(list(mining = list(mining = old, potentialMining = potential)), 1))$
    individualLayers$mining$mining
  expect_true(all(mines$generatedThisStep))
  expect_equal(nInside(mines, old[1]) + nInside(mines, old[2]), 0L)
  expect_equal(nInside(mines, potential[potential$Potential == 2], margin = -20), nrow(mines))
})

test_that("with no free potential at all, nothing is generated and the existing layer is kept", {
  set.seed(3)
  old <- box(0, 0, 3000, 3000, Class = "mining")
  dl <- list(mining = list(mining = old, potentialMining = box(0, 0, 2000, 2000, Potential = 1)))
  expect_warning(out <- suppressMessages(generate(dl, 1)), "free of existing disturbances")
  expect_equal(nrow(keepGeneratedThisStep(out$individualLayers$mining$mining)), 0L)
  dl <- suppressMessages(merged(dl, out, 1))
  expect_equal(nrow(dl$mining$mining), 1L)
  expect_equal(terra::expanse(dl$mining$mining, transform = FALSE), 9e6)
})

test_that("existingDisturbanceMask() takes polygons, lines and points, and leaves out potential and empty layers", {
  line <- terra::vect("LINESTRING (0 0, 0 1000)", crs = maskCrs)
  point <- terra::vect(cbind(5000, 5000), crs = maskCrs)
  dl <- list(mining = list(mining = box(1000, 0, 2000, 1000), potentialMining = box(0, 0, 9000, 9000)),
             roads = list(roads = line, empty = line[0]), wind = list(windTurbines = point, none = NULL))
  mask <- existingDisturbanceMask(dl, width = 15, crs = maskCrs)
  expect_equal(nrow(mask), 3L)
  expect_true(all(terra::geomtype(mask) == "polygons"))
  at <- terra::vect(cbind(c(1500, 10, 5005, 3000), c(500, 500, 5000, 500)), crs = maskCrs)
  expect_identical(rowSums(terra::relate(at, mask, "within")) > 0, c(TRUE, TRUE, TRUE, FALSE))
  # recognised by name, in any case
  expect_null(existingDisturbanceMask(list(mining = list(potentialMining = box(0, 0, 1, 1),
                                                         PotentialWind = box(0, 0, 1, 1))), 15, maskCrs))
})

test_that("existingDisturbanceMask() projects layers of another CRS", {
  other <- terra::project(box(5e5, 5e5, 501000, 501000), "EPSG:4326")
  mask <- existingDisturbanceMask(list(a = list(here = box(0, 0, 1000, 1000), there = other)), 15, maskCrs)
  expect_equal(nrow(mask), 2)
  expect_true(terra::same.crs(mask, maskCrs))
  expect_equal(terra::expanse(mask, transform = FALSE), c(1e6, 1e6), tolerance = 1e-3)
})

# ---- siting by probability (siteSelectionAsDistributing) ----

test_that("siting by probability goes on in later steps, on the free part of the ranks", {
  set.seed(4)
  # The old mine is a band through the middle of the only rank. The middle of several points drawn in
  # the two free parts is on the mine, so one point has to be drawn (grids applies to seismic lines).
  old <- box(10000, 8000, 12000, 12000, Class = "mining")
  dl <- list(mining = list(mining = old, potentialMining = box(8000, 8000, 14000, 12000, Potential = 5)))
  previous <- NULL
  for (time in 1:2) {
    out <- suppressMessages(generate(dl, time, previous, distributing = "mining", grids = 10))
    mines <- keepGeneratedThisStep(out$individualLayers$mining$mining)
    expect_gte(nrow(mines), 10)
    expect_equal(nInside(mines, old), 0)
    previous <- out$currentDisturbanceLayer
    dl <- suppressMessages(merged(dl, out, time))
  }
})

ranks <- rbind(box(0, 0, 2000, 2000, Potential = 4), box(4000, 0, 6000, 2000, Potential = 3),
               box(8000, 0, 10000, 2000, Potential = 2))
onRank4 <- box(0, 0, 2000, 2000, Class = "mining") # covers rank 4 completely

test_that("a completely disturbed rank is never drawn, whatever its weight", {
  set.seed(5)
  dl <- list(mining = list(mining = onRank4, potentialMining = ranks))
  weights <- list(mining = data.table::data.table(Potential = c(4, 3, 2), probPoly = c(0.8, 0.2, 0)))
  mines <- suppressMessages(generate(dl, 1, distributing = "mining", weights = weights))$
    individualLayers$mining$mining
  expect_true(all(mines$generatedThisStep))
  expect_equal(nInside(mines, ranks[ranks$Potential == 3], margin = -20), nrow(mines))
})

test_that("when no free rank has a weight, nothing is generated and the warning says why", {
  set.seed(6)
  dl <- list(mining = list(mining = onRank4, potentialMining = ranks))
  supplied <- list(mining = data.table::data.table(Potential = c(4, 3, 2), probPoly = c(1, 0, 0)))
  why <- "nothing is generated.*free ranks: 2, 3.*ranks with a weight: 4"
  for (weights in list(supplied, NULL)) { # supplied, and from the existing mine, which is on rank 4 only
    expect_warning(out <- suppressMessages(generate(dl, 1, distributing = "mining", weights = weights)), why)
    expect_equal(nrow(keepGeneratedThisStep(out$individualLayers$mining$mining)), 0)
  }
  none <- list(mining = list(mining = NULL, potentialMining = ranks))
  expect_warning(suppressMessages(generate(none, 1, distributing = "mining")), "ranks with a weight: none")
})

test_that("historicalRankWeights() weighs the ranks by their disturbed area, before any masking", {
  old <- rbind(box(0, 0, 1500, 1000), box(4000, 0, 4500, 1000))
  old$Potential <- 9 # a column of the existing layer does not hide the rank
  w <- historicalRankWeights(old, ranks)
  expect_equal(w$probPoly[match(c(4, 3), w$Potential)], c(0.75, 0.25))
  points <- terra::vect(cbind(c(100, 900, 5000), 500), crs = maskCrs)
  w <- historicalRankWeights(points, ranks)
  expect_equal(w$probPoly[match(c(4, 3), w$Potential)], c(2, 1) / 3)
  expect_equal(nrow(historicalRankWeights(NULL, ranks)), 0)
  expect_equal(nrow(historicalRankWeights(box(1e4, 1e4, 11000, 11000), ranks)), 0)
})

test_that("limitRankWeights() keeps the free ranks and normalises", {
  w <- data.table::data.table(Potential = c(4, 3, 2), probPoly = c(0.5, 0.3, 0.2))
  expect_equal(limitRankWeights(w, c(2, 3))$probPoly, c(0.6, 0.4))
  expect_equal(nrow(limitRankWeights(w, 1)), 0)
  expect_equal(limitRankWeights(w[3], 2)$probPoly, 1)
})
