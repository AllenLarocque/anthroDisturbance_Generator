# Generating places whole sites. Where less area is missing than the next site needs, the site is placed
# at full size with probability missing / site area, and the step ends; so the area meets the target on
# average over steps and replicates. The area is the generator's own accounted sum: each site counts in
# full, also where sites overlap. Regressions: the last site was cut to the missing area, which left
# slivers that each count as a site and can each get a road; every step with a positive rate built
# something, however small the rate; and with rates on the buffered area, the last site was shrunk after
# an overshoot.

sitesCrs <- "EPSG:3005"
sitesStudyArea <- terra::vect(terra::ext(0, 50000, 0, 50000), crs = sitesCrs) # 2500 km2
sitesTemplate <- terra::rast(sitesStudyArea, resolution = 500, vals = 1)
sitesPotential <- terra::vect(terra::ext(10000, 40000, 10000, 40000), crs = sitesCrs)
sitesPotential$Potential <- 1
oldMine <- terra::vect(terra::ext(1000, 2000, 1000, 2000), crs = sitesCrs)
oldMine$Class <- "mining"
road <- terra::vect("LINESTRING (5000 0, 5000 50000)", crs = sitesCrs)
road$Class <- "roads"

# One step asking for `targetKm2` in sites of `sizeM2`; returns the new mines, the new roads and the area
# the generator counted (from its log)
oneStep <- function(seed, targetKm2, sizeM2 = "1000000", buffered = FALSE, potential = sitesPotential) {
  dp <- data.table::data.table(
    dataName = c("mining", "roads"), dataClass = c("potentialMining", "potentialRoads"),
    disturbanceType = c("Generating", "Connecting"), disturbanceRate = c(100 * targetKm2 / 2500, NA),
    disturbanceSize = c(sizeM2, NA), disturbanceOrigin = "mining", disturbanceEnd = c("", "roads"),
    disturbanceInterval = 1L, resolutionVector = 15L)
  set.seed(seed)
  log <- file.path(Paths$outputPath, "PercentageDisturbances_1_test_sites.txt")
  unlink(log)
  capture.output(suppressMessages(suppressWarnings(out <- generateDisturbancesShp(
    disturbanceParameters = dp, disturbanceList = list(
      mining = list(mining = oldMine, potentialMining = potential), roads = list(roads = road)),
    rasterToMatch = sitesTemplate, studyArea = sitesStudyArea, fires = NULL, currentTime = 1,
    firstTime = FALSE, growthStepGenerating = 1, growthStepEnlargingPolys = 1, growthStepEnlargingLines = 1,
    currentDisturbanceLayer = NULL, connectingBlockSize = NULL,
    disturbanceRateRelatesToBufferedArea = buffered, outputsFolder = tempdir(), seismicLineGrids = 1,
    checkDisturbancesForBuffer = FALSE, runName = "test_sites", useRoadsPackage = FALSE,
    siteSelectionAsDistributing = character(0), probabilityDisturbance = NULL,
    maskWaterAndMountainsFromLines = FALSE, featuresToAvoid = NULL, altitudeCut = NA_real_,
    clusterDistance = 1000, distanceNewLinesFactor = 1, runClusteringInParallel = FALSE,
    useClusterMethod = FALSE, refinedStructure = FALSE))))
  mines <- keepGeneratedThisStep(out$individualLayers$mining$mining)
  roads <- out$individualLayers$roads$roads
  off <- as.numeric(sub("^mining mining 1 +", "", readLines(log)[1]))
  list(mines = mines, areaKm2 = if (nrow(mines)) terra::expanse(mines, transform = FALSE) / 1e6 else numeric(0),
       nRoads = if (is.null(roads)) 0L else nrow(roads), countedKm2 = targetKm2 * (1 + off / 100))
}

test_that("placeSite() keeps a site that fits, and one that does not with probability missing / area", {
  before <- { set.seed(1); .Random.seed }
  expect_true(placeSite(area = 5, missing = 5))
  expect_identical(.Random.seed, before) # no draw when the site fits
  kept <- replicate(20000, placeSite(area = 10, missing = 3))
  expect_lt(abs(mean(kept) - 0.3), 0.015) # more than 4 standard errors
})

test_that("every site has full size, and the area meets the target on average", {
  steps <- lapply(1:40, oneStep, targetKm2 = 2.4)
  areas <- unlist(lapply(steps, `[[`, "areaKm2"))
  expect_gt(min(areas), 0.5) # the random outline makes sites of 1 km2 vary between about 0.7 and 1.3
  total <- vapply(steps, function(s) sum(s$areaKm2), numeric(1))
  expect_equal(total, vapply(steps, `[[`, numeric(1), "countedKm2"), tolerance = 1e-5)
  expect_lt(abs(mean(total) - 2.4), 4 * sd(total) / sqrt(length(total)))
})

test_that("a target far below one site builds in few steps only, and then a whole site", {
  steps <- lapply(1:40, oneStep, targetKm2 = 0.1)
  n <- vapply(steps, function(s) length(s$areaKm2), integer(1))
  expect_lte(max(n), 1L)
  expect_gt(sum(n == 0L), 25L) # 36 expected
  expect_gt(sum(n), 0L) # 4 expected
  expect_gt(min(unlist(lapply(steps, `[[`, "areaKm2"))), 0.5)
  expect_true(all(vapply(steps, `[[`, numeric(1), "nRoads")[n == 0L] == 0L)) # nothing new, no road
})

test_that("with rates on the buffered area, the counted area meets the target on average", {
  # 4 km2 sites, 500 m of which is the buffer: first one or two sites per step, then one or none
  for (target in c(6, 3)) {
    steps <- lapply(1:40, oneStep, targetKm2 = target, sizeM2 = "4000000", buffered = TRUE)
    counted <- vapply(steps, `[[`, numeric(1), "countedKm2")
    expect_lt(abs(mean(counted) - target), 4 * sd(counted) / sqrt(length(counted)))
  }
})

test_that("the counted area is the sum of the sites, with overlaps, and in footprint mode also outside the study area", {
  # 4 km2 of potential along the edge of the study area, for a target of 3.5 km2: sites overlap each
  # other and reach across the edge
  strip <- terra::vect(terra::ext(49500, 50000, 20000, 28000), crs = sitesCrs)
  strip$Potential <- 1
  km2 <- function(x) sum(terra::expanse(x, transform = FALSE)) / 1e6
  unique <- function(x) km2(terra::intersect(terra::aggregate(x), sitesStudyArea))
  for (seed in 1:3) {
    foot <- oneStep(seed, targetKm2 = 3.5, potential = strip)
    expect_equal(foot$countedKm2, km2(foot$mines), tolerance = 1e-5)
    expect_gt(foot$countedKm2, 1.1 * unique(foot$mines))
    # rates on the buffered area: each site's 500 m buffer, clipped to the study area, counts in full
    buff <- oneStep(seed, targetKm2 = 3.5, buffered = TRUE, potential = strip)
    zones <- terra::buffer(buff$mines, 500)
    expect_equal(buff$countedKm2, km2(terra::intersect(zones, sitesStudyArea)), tolerance = 1e-6)
    expect_gt(buff$countedKm2, 1.01 * unique(zones))
  }
})

test_that("with rates on the buffered area, a site smaller than its buffer counts the zone of the site returned", {
  # A site smaller than a 500 m circle is placed as its centre point, and returned as a polygon a
  # fraction of a nanometre wide. Regression: the generator counted the 500 m buffer of the point,
  # whose outline differs from that of the returned polygon by about 2e-4 of the area.
  km2 <- function(x) sum(terra::expanse(x, transform = FALSE)) / 1e6
  for (seed in 1:3) {
    pts <- oneStep(seed, targetKm2 = 3, sizeM2 = "100000", buffered = TRUE)
    expect_gt(nrow(pts$mines), 1)
    expect_true(all(pts$areaKm2 < 1e-6)) # every site is a point
    zones <- terra::intersect(terra::buffer(pts$mines, 500), sitesStudyArea)
    expect_equal(pts$countedKm2, km2(zones), tolerance = 1e-6)
  }
})
