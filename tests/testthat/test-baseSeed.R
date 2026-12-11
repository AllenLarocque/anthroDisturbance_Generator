# .baseSeed: NA (default) opts out; when set it is validated at init and every event's seed is logged.
# The simulation tests need the worktree directory to carry the module's name (SpaDES modulePath).

module_name_seed <- "anthroDisturbance_Generator"

local_restore_search_path_seed <- function(envir = parent.frame()) {
  before <- search()
  withr::defer({
    for (p in setdiff(search(), before)) {
      if (startsWith(p, "package:")) suppressWarnings(try(detach(p, character.only = TRUE), silent = TRUE))
    }
  }, envir = envir)
}

seedSimRoot <- function() normalizePath(testthat::test_path("..", ".."), mustWork = TRUE)

skip_unless_module_dir <- function() {
  testthat::skip_if_not_installed("SpaDES.core")
  testthat::skip_if(basename(seedSimRoot()) != module_name_seed,
                    "run from a directory named after the module (SpaDES modulePath)")
}

seedSimArgs <- function(baseSeed, start = 2020, end = 2021) {
  distList <- createDisturbanceList()
  list(times = list(start = start, end = end),
       params = list(anthroDisturbance_Generator = list(.baseSeed = baseSeed, runInterval = 1,
                                                        saveInitialDisturbances = FALSE,
                                                        saveCurrentDisturbances = FALSE)),
       modules = "anthroDisturbance_Generator",
       paths = list(modulePath = dirname(seedSimRoot()), inputPath = tempdir(), outputPath = tempdir()),
       objects = list(studyArea = sa, rasterToMatch = r,
                      DEM = { x <- r; terra::values(x) <- 300; x },
                      rstCurrentBurn = { x <- r; terra::values(x) <- 0; x },
                      disturbanceList = list(settlements = distList$settlements[c("settlements", "potentialSettlements")],
                                             forestry = distList$forestry[c("cutblocks", "potentialCutblocks")]),
                      disturbanceParameters = createDisturbanceParameters(distList),
                      disturbanceDT = data.table::data.table()),
       loadPkgs = FALSE)
}

runSeedSim <- function(baseSeed, ...) {
  suppressMessages(suppressWarnings(SpaDES.core::spades(do.call(SpaDES.core::simInit, seedSimArgs(baseSeed, ...)))))
}

# ---- validation ------------------------------------------------------------------------------------

test_that("checkBaseSeed accepts whole seeds >= 1 that fit, and names .baseSeed when it refuses", {
  expect_true(checkBaseSeed(5, 2020, 2021))
  expect_true(checkBaseSeed(2147481, 2020, 2021))                      # largest that fits at t = 2021
  for (bad in list(0, -1, 1.5, 3e6, 2147482, NaN, Inf, "a", c(1, 2))) {
    expect_error(checkBaseSeed(bad, 2020, 2021), "\\.baseSeed", info = format(bad))
  }
  expect_error(checkBaseSeed(5, 2020, 2021.5), "whole numbers")
  expect_error(checkBaseSeed(5, 2020.5, 2021), "whole numbers")
})

test_that("an invalid .baseSeed stops the run at init, naming the parameter", {
  skip_unless_module_dir(); local_restore_search_path_seed()
  for (bad in c(0, -1, 1.5, 3e6)) {
    expect_error(runSeedSim(bad), "\\.baseSeed", info = format(bad))
  }
})

test_that(".baseSeed = NA runs and writes no seed log", {
  skip_unless_module_dir(); local_restore_search_path_seed()
  out <- runSeedSim(NA_real_)
  expect_null(out$generatorSeeds)
})

# ---- the seed log ----------------------------------------------------------------------------------

test_that(".baseSeed = 5 logs one row per event with seed 5000 + its time", {
  skip_unless_module_dir(); local_restore_search_path_seed()
  out <- runSeedSim(5)
  expected <- data.table::data.table(
    time = c(rep(2020, 6), 2021, 2021),
    eventType = c("init", "calculatingSize", "calculatingRate", "generatingDisturbances",
                  "updatingDisturbanceList", "plot", "generatingDisturbances", "updatingDisturbanceList"),
    seed = c(rep(7020L, 6), 7021L, 7021L))
  expect_equal(as.data.frame(out$generatorSeeds), as.data.frame(expected))
})

# ---- same seed, fresh processes (a regression: passes on code that already reseeds every event) ----

test_that("two fresh processes with .baseSeed = 5 give identical currentDisturbanceLayer", {
  skip_unless_module_dir()
  testthat::skip_if_not_installed("callr")
  helperFile <- normalizePath(testthat::test_path("helper-disturbance-fixtures.R"))
  child <- function(root, helperFile) {
    suppressPackageStartupMessages({library(data.table); library(sf); library(terra)})
    source(helperFile)
    library(SpaDES.core)
    distList <- createDisturbanceList()
    sim <- suppressWarnings(simInit(
      times = list(start = 2020, end = 2021),
      params = list(anthroDisturbance_Generator = list(.baseSeed = 5, runInterval = 1,
                                                       saveInitialDisturbances = FALSE, saveCurrentDisturbances = FALSE)),
      modules = "anthroDisturbance_Generator",
      paths = list(modulePath = dirname(root), inputPath = tempdir(), outputPath = tempdir()),
      objects = list(studyArea = sa, rasterToMatch = r, DEM = { x <- r; values(x) <- 300; x },
                     rstCurrentBurn = { x <- r; values(x) <- 0; x },
                     disturbanceList = list(settlements = distList$settlements[c("settlements", "potentialSettlements")],
                                            forestry = distList$forestry[c("cutblocks", "potentialCutblocks")]),
                     disturbanceParameters = createDisturbanceParameters(distList),
                     disturbanceDT = data.table()),
      loadPkgs = FALSE))
    out <- suppressMessages(suppressWarnings(spades(sim)))
    plain <- function(x) {
      if (inherits(x, "SpatVector")) list(terra::geom(x, wkt = TRUE), as.data.frame(x))
      else if (inherits(x, "SpatRaster")) terra::values(x)[, 1]
      else if (is.list(x)) lapply(x, plain)
      else x
    }
    plain(out$currentDisturbanceLayer)
  }
  run <- function() callr::r(child, list(root = seedSimRoot(), helperFile = helperFile), libpath = .libPaths())
  a <- run(); b <- run()
  expect_gt(length(a), 0L)
  expect_identical(a, b)
})
