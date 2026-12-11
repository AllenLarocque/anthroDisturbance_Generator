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

seedSimArgs <- function(baseSeed, start = 2020, end = 2021, extraParams = list()) {
  distList <- createDisturbanceList()
  list(times = list(start = start, end = end),
       params = list(anthroDisturbance_Generator = utils::modifyList(
         list(.baseSeed = baseSeed, runInterval = 1, saveInitialDisturbances = FALSE,
              saveCurrentDisturbances = FALSE), extraParams)),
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
  expect_true(checkBaseSeed(5, c(2020, 2021)))
  expect_true(checkBaseSeed(2147481, c(2020, 2021)))                   # largest that fits at t = 2021
  for (bad in list(0, -1, 1.5, 3e6, 2147482, NaN, NA_real_, Inf, "a", c(1, 2))) {
    expect_error(checkBaseSeed(bad, c(2020, 2021)), "\\.baseSeed", info = format(bad))
  }
  expect_error(checkBaseSeed(5, c(2020, 2020.5, 2021)), "whole number.*2020.5")
  expect_error(checkBaseSeed(5, c(2020, NA)), "whole number")
  expect_error(checkBaseSeed(5, -3e9), "integer range")           # a very negative time cannot give an integer seed
})

test_that("baseSeedSchedule lists the generator and plot times that fall in the window", {
  expect_equal(baseSeedSchedule(2020, 2022, runInterval = 1, plotInitialTime = 2020, plotInterval = NA), 2020:2022)
  expect_equal(baseSeedSchedule(2020, 2021, runInterval = 0.5, plotInitialTime = NA, plotInterval = NA), c(2020, 2020.5, 2021))
  expect_true(2020.5 %in% baseSeedSchedule(2020, 2021, runInterval = 1, plotInitialTime = 2020.5, plotInterval = NA))
  expect_true(2020.25 %in% baseSeedSchedule(2020, 2021, runInterval = 1, plotInitialTime = 2020, plotInterval = 0.25))
  expect_equal(baseSeedSchedule(2020, 2030, runInterval = 10, plotInitialTime = 2020, plotInterval = NA), c(2020, 2030))
})

test_that("an invalid .baseSeed stops the run at init, naming the parameter", {
  skip_unless_module_dir(); local_restore_search_path_seed()
  for (bad in c(0, -1, 1.5, 3e6)) {
    expect_error(runSeedSim(bad), "\\.baseSeed", info = format(bad))
  }
})

test_that("NaN is an invalid seed, not an opt-out; only NA opts out", {
  skip_unless_module_dir(); local_restore_search_path_seed()
  expect_error(runSeedSim(NaN), "\\.baseSeed")
})

test_that("a fractional event schedule is refused at init, before anything is generated", {
  skip_unless_module_dir(); local_restore_search_path_seed()
  msgs <- character(0)
  collect <- function(extra) withCallingHandlers(
    expect_error(suppressWarnings(SpaDES.core::spades(do.call(SpaDES.core::simInit, seedSimArgs(5, extraParams = extra)))),
                 "whole"),
    message = function(m) { msgs <<- c(msgs, conditionMessage(m)); invokeRestart("muffleMessage") })
  collect(list(runInterval = 0.5))                                   # whole endpoints, half-year schedule
  collect(list(.plotInitialTime = 2020.5))
  collect(list(.plotInterval = 0.25, .plotInitialTime = 2020))
  expect_gt(length(msgs), 0L)                                        # the handler saw the run
  expect_false(any(grepl("anthrD:(calculatingSize|calculatingRate|generatingDisturbances)", msgs)))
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
