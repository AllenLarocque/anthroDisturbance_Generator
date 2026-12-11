## Keys of the intermediate disturbance lists: outer keys (sectors) must all be named, class keys
## inside a sector must be named and unique once repeated sector entries are combined, a class
## list that does not match its names stops, and a missing random study area stops clearly.

distList  <- createDisturbanceList()
distParam <- createDisturbanceParameters(distList)
updAll    <- createUpdatedLayersAll()

pt <- function(x, y) {
  v <- terra::vect(sf::st_sfc(sf::st_point(c(x, y))))
  terra::crs(v) <- terra::crs(r)
  v
}
ln <- function() {
  v <- terra::vect(sf::st_sfc(sf::st_linestring(rbind(c(1, 5), c(2, 5)))))
  terra::crs(v) <- terra::crs(r)
  v
}

## Both rows Enlarging with an empty end (replace) so the test is about keys, not geometry
distParamPipes <- data.table::rbindlist(list(
  distParam,
  data.table::data.table(dataName = "pipelines", dataClass = c("roads", "pipelines"),
                         disturbanceType = "Enlarging", disturbanceRate = 0.1,
                         disturbanceSize = NA_character_,
                         disturbanceOrigin = c("roads", "pipelines"), disturbanceEnd = "",
                         disturbanceInterval = 1L, resolutionVector = .DEFAULT_RESOLUTION)
), fill = TRUE)

withLayers <- function(layers) {
  u <- updAll
  u$individualLayers <- layers
  u
}
run <- function(layers) {
  replaceListFast(disturbanceList = distList, updatedLayersAll = withLayers(layers),
                  currentTime = 42L, disturbanceParameters = distParamPipes)
}

test_that("repeated sector entries with different classes keep both classes under their names", {
  out <- run(list(pipelines = list(pipelines = pt(2, 2)), pipelines = list(roads = ln())))
  expect_true(all(c("pipelines", "roads") %in% names(out$pipelines)))
  expect_equal(sum(names(out$pipelines) == "roads"), 1L)
  expect_equal(sum(names(out$pipelines) == "pipelines"), 1L)
  expect_s4_class(out$pipelines$roads, "SpatVector")
  expect_equal(geomtype(out$pipelines$roads), "lines")
  expect_equal(geomtype(out$pipelines$pipelines), "points")
})

test_that("the same class in two repeated sector entries stops with a duplicate-class error", {
  expect_error(run(list(pipelines = list(roads = ln()), pipelines = list(roads = ln()))),
               "duplicate class")
})

test_that("an unnamed layer among named siblings of a sector stops", {
  expect_error(run(list(pipelines = list(roads = ln(), pt(2, 2)))), "unnamed")
  expect_error(run(list(pipelines = list(roads = ln()), pipelines = list(pt(2, 2)))), "unnamed")
})

test_that("an updated layer list with a missing outer key stops before mapping", {
  expect_error(run(setNames(list(list(roads = ln()), list(pipelines = pt(2, 2))),
                            c("pipelines", ""))), "outer key")
  expect_error(run(unname(list(list(roads = ln())))), "outer key")
})

test_that("checkOuterKeys accepts complete keys and rejects NULL, empty and NA", {
  expect_silent(checkOuterKeys(list(a = 1, b = 2), "ctx"))
  expect_error(checkOuterKeys(list(1, 2), "ctx"), "ctx.*outer key")
  expect_error(checkOuterKeys(setNames(list(1, 2), c("a", "")), "ctx"), "outer key")
  expect_error(checkOuterKeys(setNames(list(1, 2), c("a", NA)), "ctx"), "outer key")
  expect_silent(checkOuterKeys(list(), "ctx"))
})

test_that("nameClassLayers names the layers, and stops when counts differ", {
  lays <- list(1, NULL, 3)
  expect_equal(names(nameClassLayers(lays, c("x", "y", "z"), "sector")), c("x", "y", "z"))
  expect_error(nameClassLayers(lays, c("x", "y"), "sector"), "sector.*does not match")
  expect_error(nameClassLayers(lays, NULL, "sector"), "does not match")
  ## all-NULL layers need no names
  expect_equal(nameClassLayers(list(NULL, NULL), NULL, "sector"), list(NULL, NULL))
})

test_that("checkNewDist accepts a nonempty SpatVector (one or several features)", {
  one  <- pt(2, 2)
  many <- rbind(pt(1, 1), pt(3, 3))
  expect_identical(checkNewDist(one, "Energy", 10), one)
  expect_identical(checkNewDist(many, "Energy", 10), many)   # is.na() on this errors
})

test_that("checkNewDist stops on NA, NULL, a non-SpatVector and a zero-row SpatVector", {
  for (bad in list(NA, NULL, 1, pt(1, 1)[0, ])) {
    expect_error(checkNewDist(bad, "Energy", 10), "randomStudyArea.*Energy")
  }
})
