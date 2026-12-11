# .inputObjects() must never evaluate code fetched from the network. When disturbanceParameters is not
# supplied and data/paramsGeneral.txt is missing, it has to stop with a message that names the expected path.
# The helpers .inputObjects() calls are mocked in a private environment: dget() reports (and fails on) any
# http(s) argument instead of fetching it, so this test cannot reach the network even against unfixed code.

inputObjectsEnv <- function(modPath, dgetCalls) {
  env <- new.env(parent = globalenv())
  modFile <- testthat::test_path("..", "..", "anthroDisturbance_Generator.R")
  for (e in parse(modFile, keep.source = FALSE)) {
    if (is.call(e) && identical(e[[1]], as.name("<-")) && identical(e[[2]], as.name(".inputObjects"))) {
      eval(e, env)
    }
  }
  env$dataPath <- function(sim) tempdir()
  env$currentModule <- function(sim) "anthroDisturbance_Generator"
  env$modulePath <- function(sim) modPath
  env$suppliedElsewhere <- function(object, sim, ...) object != "disturbanceParameters"
  env$dget <- function(file, ...) {
    dgetCalls$files <- c(dgetCalls$files, file)
    if (grepl("^https?://", file)) stop("TEST GUARD: dget() called with a URL: ", file, call. = FALSE)
    base::dget(file, ...)
  }
  env
}

test_that(".inputObjects stops, without any dget() on a URL, when paramsGeneral.txt is missing", {
  testthat::skip_on_cran()
  modPath <- withr::local_tempdir()   # no anthroDisturbance_Generator/data/paramsGeneral.txt under it
  calls <- new.env()
  env <- inputObjectsEnv(modPath, calls)
  expected <- file.path(modPath, "anthroDisturbance_Generator", "data", "paramsGeneral.txt")
  err <- tryCatch(env$.inputObjects(list2env(list())), error = function(e) e)
  expect_s3_class(err, "error")
  expect_false(grepl("TEST GUARD", conditionMessage(err), fixed = TRUE))
  expect_match(conditionMessage(err), expected, fixed = TRUE)
  expect_match(conditionMessage(err), "disturbanceParameters", fixed = TRUE)
  expect_false(any(grepl("^https?://", calls$files)))
})

test_that(".inputObjects still reads the local paramsGeneral.txt when it exists", {
  testthat::skip_on_cran()
  modPath <- withr::local_tempdir()
  dataDir <- file.path(modPath, "anthroDisturbance_Generator", "data")
  dir.create(dataDir, recursive = TRUE)
  file.copy(testthat::test_path("..", "..", "data", "paramsGeneral.txt"), dataDir)
  calls <- new.env()
  env <- inputObjectsEnv(modPath, calls)
  sim <- list2env(list())
  try(env$.inputObjects(sim), silent = TRUE)   # later steps need a full sim; only the parameter step matters
  expect_s3_class(sim$disturbanceParameters, "data.table")
  expect_false(any(grepl("^https?://", calls$files)))
})
