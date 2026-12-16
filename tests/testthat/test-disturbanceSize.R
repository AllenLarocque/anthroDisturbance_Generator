# disturbanceSize is data, not code: it is parsed once against a closed grammar and never evaluated
# with eval(parse()). These tests cover the parser, and both consumers (raster generateDisturbances,
# vector generateDisturbancesShp). An inert function `f` that writes a sentinel file proves that
# nothing in a rejected string was executed.

sizeSentinel <- function() file.path(tempdir(), "disturbanceSize-sentinel")

withSentinelF <- function(code) {
  unlink(sizeSentinel())
  assign("f", function(...) { file.create(sizeSentinel()); 10 }, envir = globalenv())
  on.exit(rm("f", envir = globalenv()), add = TRUE)
  force(code)
}

rejected <- c(
  "rtnorm(1, 10, 2); file.remove('a')",
  "rtnorm(1, mean = f(), 2)",
  "rtnorm(2, 10, 2)",
  "rtnorm(1, 10, NA)",
  "rtnorm(1, 10, 2, me = 3)",
  "rtnorm(1, mean = 10, mean = 11, sd = 2)",# duplicate name
  "rtnorm(1, 10, 2, 0, 5, 6)",              # too many arguments
  "rtnorm(1, 10, sd = 0)",                  # sd not positive
  "rtnorm(1, 10, 2, lower = -Inf)",         # non-finite bound
  "rtnorm(1, 10, 2, lower = 6, upper = 5)", # reversed bounds
  "rtnorm(NA_real_, 10, 2)",                # n not finite
  "rtnorm(NaN, 10, 2)",
  "rtnorm(1, sd = Inf)",
  "rtnorm(1, 10, 2, lower = f())",
  "base::rtnorm(1, 10, 2)",
  "msm::rtnorm(rtnorm(1, 1, 1), 10, 2)",    # nested call
  "max(stats::rnorm(1, 20000, 3000), 1)",
  "f()",
  "-5", "0", "Inf", "NA", "x", "1; 2", ""
)

test_that("parseDisturbanceSize accepts numbers and the calculateSize() form, positional or named", {
  expect_equal(parseDisturbanceSize("5000")$value, 5000)
  expect_equal(parseDisturbanceSize(50)$value, 50)
  s <- parseDisturbanceSize("msm::rtnorm(1, 12.5, 3.1, lower = 0)")   # R/calculateSize.R:65
  expect_equal(s, list(type = "rtnorm", mean = 12.5, sd = 3.1, lower = 0, upper = Inf))
  expect_equal(parseDisturbanceSize("rtnorm(1, 20000, 4000, lower = 5000)")$lower, 5000)
  expect_equal(parseDisturbanceSize("rtnorm(1, 30000, 9000, lower=0)")$sd, 9000)
  s2 <- parseDisturbanceSize("rtnorm(n = 1, sd = 2, mean = -3, lower = -10, upper = 40)")
  expect_equal(c(s2$mean, s2$sd, s2$lower, s2$upper), c(-3, 2, -10, 40))
  expect_equal(parseDisturbanceSize("rtnorm(1, 10, 2)")$upper, Inf)   # omitted bounds keep msm defaults
})

test_that("parseDisturbanceSize accepts every valid rtnorm form, including omitted optional arguments", {
  s <- parseDisturbanceSize("rtnorm(1, lower = 5)")            # msm defaults mean = 0, sd = 1
  expect_equal(c(s$mean, s$sd, s$lower, s$upper), c(0, 1, 5, Inf))
  set.seed(1); expect_gt(drawDisturbanceSize(s), 5)
  expect_equal(parseDisturbanceSize("rtnorm(1)")$sd, 1)
  expect_equal(parseDisturbanceSize("rtnorm(1, 10)")$sd, 1)
  expect_equal(parseDisturbanceSize("msm::rtnorm(n = 1, sd = 3)")$mean, 0)
  eq <- parseDisturbanceSize("rtnorm(1, 10, 2, lower = 5, upper = 5)")   # equal bounds are allowed
  expect_equal(drawDisturbanceSize(eq), 5)
})

test_that("parseDisturbanceSize rejects everything else before evaluating anything", {
  withSentinelF({
    for (x in rejected) {
      expect_error(parseDisturbanceSize(x, class = "cutblocks"), "Invalid disturbanceSize", info = x)
    }
    expect_false(file.exists(sizeSentinel()))
  })
})

test_that("a non-finite n is rejected with the targeted error and the class name", {
  expect_error(parseDisturbanceSize("rtnorm(NaN, 10, 2)", class = "cutblocks"), "Invalid disturbanceSize.*cutblocks")
  expect_error(parseDisturbanceSize("rtnorm(NA_real_, 10, 2)", class = "cutblocks"), "Invalid disturbanceSize.*cutblocks")
})

test_that("a non-finite sd (one-polygon fit) errors at parse and names the class", {
  expect_error(parseDisturbanceSize("msm::rtnorm(1, 5, NA, lower = 0)", class = "singlePoly"),
               "singlePoly")
  expect_error(parseDisturbanceSize("msm::rtnorm(1, 5, NaN, lower = 0)", class = "singlePoly"),
               "Invalid disturbanceSize")
})

test_that("drawDisturbanceSize returns one finite positive number by explicit dispatch", {
  set.seed(1)
  x <- drawDisturbanceSize(parseDisturbanceSize("msm::rtnorm(1, 12.5, 3.1, lower = 0)"))
  expect_length(x, 1L); expect_true(is.finite(x) && x > 0)
  expect_equal(drawDisturbanceSize(parseDisturbanceSize("7")), 7)
  # a truncation that cannot give a positive value is refused, not passed on
  expect_error(drawDisturbanceSize(parseDisturbanceSize("rtnorm(1, -5, 1, lower = -9, upper = -1)")),
               "positive")
})

# ---- both consumers --------------------------------------------------------------------------------

forestryFixture <- function(size) {
  dl <- createDisturbanceList(crs(r))
  dp <- createDisturbanceParameters(dl)[dataName == "forestry"]
  dp[, disturbanceSize := size]
  dp <- rbind(dp, data.table(dataName = "pipelines", dataClass = "roads", disturbanceType = "Connecting",
                             disturbanceRate = NA_real_, disturbanceSize = NA_character_,
                             disturbanceOrigin = "cutblocks", disturbanceEnd = "roads",
                             disturbanceInterval = 1L, resolutionVector = 15), fill = TRUE)
  list(dp = dp, dl = c(dl["forestry"], list(pipelines = list(roads = dl$pipelines$roads))))
}

runRaster <- function(size) {
  fx <- forestryFixture(size)
  Paths <<- list(outputPath = tempdir())
  suppressMessages(suppressWarnings(generateDisturbances(
    disturbanceParameters = fx$dp, disturbanceList = fx$dl, rasterToMatch = r, studyArea = sa,
    fires = NULL, currentTime = 2010, growthStepGenerating = 1, growthStepEnlargingPolys = 1,
    growthStepEnlargingLines = 1, currentDisturbanceLayer = NULL, connectingBlockSize = 500L,
    disturbanceRateRelatesToBufferedArea = TRUE, outputsFolder = tempdir(), runName = "size")))
}

runVector <- function(size) {
  fx <- forestryFixture(size)
  Paths <<- list(outputPath = tempdir())
  suppressMessages(suppressWarnings(generateDisturbancesShp(
    disturbanceParameters = fx$dp, disturbanceList = fx$dl, rasterToMatch = r, studyArea = sa,
    fires = NULL, currentTime = 2010, firstTime = FALSE, growthStepGenerating = 1,
    growthStepEnlargingPolys = 1, growthStepEnlargingLines = 1, currentDisturbanceLayer = NULL,
    connectingBlockSize = 500L, disturbanceRateRelatesToBufferedArea = TRUE, outputsFolder = tempdir(),
    runName = "size", seismicLineGrids = 1, checkDisturbancesForBuffer = FALSE, useRoadsPackage = FALSE,
    siteSelectionAsDistributing = character(0), probabilityDisturbance = NULL,
    maskWaterAndMountainsFromLines = FALSE, featuresToAvoid = NULL, altitudeCut = NA_real_,
    clusterDistance = NA_real_, distanceNewLinesFactor = 1, runClusteringInParallel = FALSE,
    useClusterMethod = FALSE, refinedStructure = FALSE)))
}

for (consumer in c("raster", "vector")) {
  run <- if (consumer == "raster") runRaster else runVector

  test_that(paste0("the ", consumer, " size consumer runs the calculateSize() form and the shipped fixtures"), {
    testthat::skip_if_not_installed("msm")
    for (size in c("msm::rtnorm(1, 20000, 4000, lower = 0)", "rtnorm(1, 20000, 4000, lower = 5000)", "10000")) {
      out <- run(size)
      expect_true(all(c("individualLayers", "currentDisturbanceLayer") %in% names(out)), info = size)
    }
  })

  test_that(paste0("the ", consumer, " size consumer rejects malicious-shaped sizes before executing them"), {
    withSentinelF({
      for (x in c("rtnorm(1, 10, 2); file.remove('a')", "rtnorm(1, mean = f(), 2)", "rtnorm(2, 10, 2)",
                  "rtnorm(1, 10, NA)", "rtnorm(1, 10, 2, me = 3)", "f()")) {
        expect_error(run(x), "Invalid disturbanceSize.*cutblocks", info = x)
      }
      expect_false(file.exists(sizeSentinel()))
    })
  })
}
