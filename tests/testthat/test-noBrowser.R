# browser() is a leftover debugging stop: run non-interactively it either halts with an unhelpful
# "non-interactive browser()" error or is skipped, depending on the R version. The module must fail
# with a named error (or warn, where it continues on purpose) instead.

test_that("replaceListFast stops, instead of entering browser(), when the updated layers have no names", {
  testthat::skip_on_cran()
  distList  <- createDisturbanceList()
  distParam <- createDisturbanceParameters(distList)
  updAll    <- createUpdatedLayersAll()
  # an unnamed layer inside the sector: names(upToDate) is NULL after unlisting
  updAll$individualLayers$settlements <- unname(updAll$individualLayers$settlements)
  expect_error(
    replaceListFast(disturbanceList = distList, updatedLayersAll = updAll,
                    currentTime = 42, disturbanceParameters = distParam),
    "replaceListFast.*names"
  )
})

test_that("no live browser() call remains in the module code", {
  testthat::skip_on_cran()
  root <- normalizePath(testthat::test_path("..", ".."), mustWork = TRUE)
  files <- c(list.files(file.path(root, "R"), pattern = "[.][Rr]$", full.names = TRUE),
             file.path(root, "anthroDisturbance_Generator.R"))
  live <- unlist(lapply(files, function(f) {
    exprs <- parse(f, keep.source = TRUE)        # comments are not code, so they are not found
    hits <- character()
    walk <- function(e) {
      if (is.call(e)) {
        if (identical(e[[1]], as.name("browser"))) hits <<- c(hits, "browser()")
        for (a in as.list(e)) if (!missing(a)) walk(a)
      } else if (is.pairlist(e)) for (a in as.list(e)) if (!missing(a)) walk(a)
    }
    for (e in exprs) walk(e)
    if (length(hits)) paste0(basename(f), ": ", length(hits), " live browser() call(s)")
  }))
  expect_length(live, 0)
})
