# .inputObjects() must never evaluate code fetched from the network. When disturbanceParameters is not
# supplied and data/paramsGeneral.csv is missing, it has to stop with a message that names the expected path.
# The test runs inside an offline boundary: base::dget() and utils::download.file() are mocked to record the call
# and fail, and the proxy variables point at an unroutable local port, so nothing can reach the network even
# against unfixed code. The default table is data (data/paramsGeneral.csv, since 27a), so dget() is never called.

offlineBoundary <- function(calls, envir = parent.frame()) {
  withr::local_envvar(c(http_proxy = "http://127.0.0.1:9", https_proxy = "http://127.0.0.1:9"), .local_envir = envir)
  testthat::local_mocked_bindings(
    dget = function(file, ...) {
      calls$files <- c(calls$files, file)
      stop("TEST GUARD: dget() must not be called (", file, ")", call. = FALSE)
    },
    .package = "base", .env = envir)
  testthat::local_mocked_bindings(
    download.file = function(url, ...) {
      calls$files <- c(calls$files, url)
      stop("TEST GUARD: download.file() must not be called (", url, ")", call. = FALSE)
    },
    .package = "utils", .env = envir)
}

inputObjectsEnv <- function(modPath) {
  env <- new.env(parent = globalenv())
  modFile <- testthat::test_path("..", "..", "anthroDisturbance_Generator.R")
  for (e in parse(modFile, keep.source = FALSE)) {
    if (is.call(e) && identical(e[[1]], as.name("<-")) && identical(e[[2]], as.name(".inputObjects"))) {
      eval(e, env)
    }
  }
  # SpaDES.core::dataPath(sim) = file.path(modulePath(sim, module), module, "data"): the loaded copy's data folder.
  # Here the loaded copy is the first root holding the module file (else the first existing module folder).
  env$dataPath <- function(sim) {
    dirs <- file.path(modPath, "anthroDisturbance_Generator")
    hit <- file.exists(file.path(dirs, "anthroDisturbance_Generator.R"))
    act <- if (any(hit)) dirs[hit][1L] else if (any(dir.exists(dirs))) dirs[dir.exists(dirs)][1L] else dirs[1L]
    file.path(act, "data")
  }
  env$currentModule <- function(sim) "anthroDisturbance_Generator"
  env$modulePath <- function(sim) modPath
  env$P <- function(sim) list(useRoadsPackage = FALSE, maskWaterAndMountainsFromLines = FALSE)
  env$suppliedElsewhere <- function(object, sim, ...) object != "disturbanceParameters"
  env
}

test_that(".inputObjects stops, without any dget() or download, when paramsGeneral.csv is missing", {
  testthat::skip_on_cran()
  modPath <- withr::local_tempdir()   # no anthroDisturbance_Generator/data/paramsGeneral.csv under it
  calls <- new.env()
  offlineBoundary(calls)
  env <- inputObjectsEnv(modPath)
  expected <- file.path(modPath, "anthroDisturbance_Generator", "data", "paramsGeneral.csv")
  err <- tryCatch(env$.inputObjects(list2env(list())), error = function(e) e)
  expect_s3_class(err, "error")
  expect_false(grepl("TEST GUARD", conditionMessage(err), fixed = TRUE))
  expect_match(conditionMessage(err), expected, fixed = TRUE)
  expect_match(conditionMessage(err), "disturbanceParameters", fixed = TRUE)
  expect_null(calls$files)
})

test_that(".inputObjects reads the local paramsGeneral.csv when it exists, offline and without dget()", {
  testthat::skip_on_cran()
  modPath <- withr::local_tempdir()
  dataDir <- file.path(modPath, "anthroDisturbance_Generator", "data")
  dir.create(dataDir, recursive = TRUE)
  file.copy(testthat::test_path("..", "..", "data", "paramsGeneral.csv"), dataDir)
  calls <- new.env()
  offlineBoundary(calls)
  env <- inputObjectsEnv(modPath)
  sim <- list2env(list())
  expect_no_error(env$.inputObjects(sim))
  expect_s3_class(sim$disturbanceParameters, "data.table")
  expect_equal(nrow(sim$disturbanceParameters), 11L)
  expect_null(calls$files)
})

test_that(".inputObjects finds the module when modulePath() holds several paths", {
  testthat::skip_on_cran()
  empty <- withr::local_tempdir()
  modPath <- withr::local_tempdir()
  dataDir <- file.path(modPath, "anthroDisturbance_Generator", "data")
  dir.create(dataDir, recursive = TRUE)
  file.copy(testthat::test_path("..", "..", "data", "paramsGeneral.csv"), dataDir)
  calls <- new.env()
  offlineBoundary(calls)
  env <- inputObjectsEnv(c(empty, modPath))
  sim <- list2env(list())
  expect_no_error(env$.inputObjects(sim))
  expect_s3_class(sim$disturbanceParameters, "data.table")
  expect_equal(nrow(sim$disturbanceParameters), 11L)
  expect_null(calls$files)
})

test_that("the default parameter table loads exactly as the old dget() table did (types, NAs, empty strings)", {
  # The table paramsGeneral.txt held before the CSV migration, verbatim.
  old <- structure(list(dataName = c("Energy", "settlements", "oilGas",
    "roads", "roads", "roads", "roads", "oilGas", "oilGas", "mining", "forestry"),
    dataClass = c("potentialPowerLines", "potentialSettlements", "potentialPipeline", "potentialRoads",
                  "potentialRoads", "potentialRoads", "potentialRoads", "potentialOilGas",
                  "potentialSeismicLines", "potentialMining", "potentialCutblocks"),
    disturbanceType = c("Connecting", "Enlarging", "Connecting", "Connecting", "Connecting", "Connecting",
                        "Connecting", "Generating", "Generating", "Generating", "Generating"),
    disturbanceRate = c(NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA),
    disturbanceSize = rep(NA_character_, 11),
    disturbanceOrigin = c("windTurbines", "settlements", "oilGas", "cutblocks", "windTurbines", "oilGas",
                          "mining", "oilGas", "seismicLines", "mining", "cutblocks"),
    disturbanceEnd = c("powerLines", "", "pipeline", "roads", "roads", "roads", "roads", "", "", "", ""),
    disturbanceInterval = rep(10L, 11), resolutionVector = rep(15L, 11)),
    row.names = c(NA, -11L), class = "data.frame")
  got <- readDisturbanceParametersCsv(testthat::test_path("..", "..", "data", "paramsGeneral.csv"))
  expect_identical(as.data.frame(got), old)
  expect_s3_class(got, "data.table")
  # empty strings are kept distinct from NA
  expect_identical(got$disturbanceEnd[2], "")
  expect_false(anyNA(got$disturbanceEnd))
  expect_true(all(is.na(got$disturbanceSize)))
})

test_that("readDisturbanceParametersCsv evaluates nothing and rejects a table with other columns", {
  tmp <- withr::local_tempfile(fileext = ".csv")
  writeLines(c('"a","b"', '1,2'), tmp)
  expect_error(readDisturbanceParametersCsv(tmp), "expected")
})

test_that("fractional rates in the CSV load as numeric; an all-missing column stays logical NA", {
  tmp <- withr::local_tempfile(fileext = ".csv")
  tbl <- utils::read.csv(testthat::test_path("..", "..", "data", "paramsGeneral.csv"), na.strings = "NA")
  tbl$disturbanceRate <- c(0.25, NA, 1, rep(NA, 8))
  utils::write.csv(tbl, tmp, row.names = FALSE, na = "NA")
  got <- readDisturbanceParametersCsv(tmp)
  expect_type(got$disturbanceRate, "double")
  expect_equal(got$disturbanceRate, c(0.25, NA, 1, rep(NA, 8)))
  expect_type(readDisturbanceParametersCsv(testthat::test_path("..", "..", "data", "paramsGeneral.csv"))$disturbanceRate, "logical")
})

test_that(".inputObjects reads the CSV of the active module copy, never of a later copy on modulePath()", {
  testthat::skip_on_cran()
  active <- withr::local_tempdir(); stale <- withr::local_tempdir()
  for (root in c(active, stale)) {
    dir.create(file.path(root, "anthroDisturbance_Generator", "data"), recursive = TRUE)
    file.create(file.path(root, "anthroDisturbance_Generator", "anthroDisturbance_Generator.R"))
  }
  file.copy(testthat::test_path("..", "..", "data", "paramsGeneral.csv"),
            file.path(stale, "anthroDisturbance_Generator", "data"))   # only the second copy has a CSV
  calls <- new.env(); offlineBoundary(calls)
  env <- inputObjectsEnv(c(active, stale))
  err <- tryCatch(env$.inputObjects(list2env(list())), error = function(e) e)
  expect_s3_class(err, "error")
  expect_match(conditionMessage(err), file.path(active, "anthroDisturbance_Generator", "data"), fixed = TRUE)
})
