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

test_that("the scanner finds browser() and base::browser(), including nested in a call", {
  hits <- function(code) findBrowserCalls(parse(text = code, keep.source = FALSE))
  expect_equal(hits("browser()"), 1L)
  expect_equal(hits("f(base::browser())"), 1L)
  expect_equal(hits("g <- function(x) { if (x) h(i(browser())) }"), 1L)
  expect_equal(hits("function() base::browser()"), 1L)
  expect_equal(hits("browser(); base::browser()"), 2L)
  expect_equal(hits("x$browser; browserInfo(); y <- 'browser()'; # browser()\nz <- 1"), 0L)
  # the original scan (head of call == symbol `browser`) misses the qualified form
  original <- function(e) is.call(e) && identical(e[[1]], as.name("browser"))
  expect_false(original(quote(base::browser())))
})

test_that("no live browser() or base::browser() call remains in the module code (R/ scanned recursively)", {
  testthat::skip_on_cran()
  root <- normalizePath(testthat::test_path("..", ".."), mustWork = TRUE)
  files <- c(list.files(file.path(root, "R"), pattern = "[.][Rr]$", full.names = TRUE, recursive = TRUE),
             file.path(root, "anthroDisturbance_Generator.R"))
  live <- unlist(lapply(files, function(f) {
    n <- findBrowserCalls(parse(f, keep.source = FALSE))
    if (n) paste0(basename(f), ": ", n, " live browser() call(s)")
  }))
  expect_length(live, 0)
})
