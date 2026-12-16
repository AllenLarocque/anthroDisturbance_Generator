# The rate cache key covers everything that determines the cached value (source URLs, prepared-file
# checksums, template, flags, class mapping, aggregateSameDisturbances). Local fixtures only: the
# functions that would download or prepare data are replaced by plain substitution (no mockery).

# run `fn` with some of the names it resolves replaced (substitution, no mocking package)
withSubstituted <- function(fn, ...) {
  environment(fn) <- list2env(list(...), parent = environment(fn))
  fn
}

rcStudyArea <- function(size = 1) {
  terra::as.polygons(terra::rast(nrows = 1, ncols = 1, xmin = 0, xmax = size, ymin = 0, ymax = size,
                                 crs = "EPSG:4326"))
}
rcRtm <- function() terra::rast(nrows = 1, ncols = 1, xmin = 0, xmax = 1, ymin = 0, ymax = 1, crs = "EPSG:4326")

rcDT <- data.table::data.table(fieldToSearch = "Class", classToSearch = "C1", dataName = "dn1",
                               dataClass = "orig1")

# four local "prepared" source files, as prepInputs() would leave them under destinationPath
rcPrepared <- function(dir, content = "a") {
  tf <- c(NEW = "lines2015.shp", NEW = "polys2015.shp", OLD = "linesOld.shp", OLD = "polysOld.shp")
  for (f in unname(tf)) writeLines(paste(content, f), file.path(dir, f))
  writeLines("sidecar", file.path(dir, "lines2015.dbf"))
  list(NEW = unname(tf[1:2]), OLD = unname(tf[3:4]))
}

rcLayers <- function() createDisturbanceList(crs = "EPSG:3005")   # helper-disturbance-fixtures.R

rcIdentity <- function(dir, tf, urlNEW = "https://example.invalid/new.zip", RTM = rcRtm(),
                       buffered = TRUE, mask = TRUE, dt = rcDT, layers = rcLayers()) {
  rateInputIdentity(urlNEW = urlNEW, urlOLD = "https://example.invalid/old.zip",
                    archiveNEW = "new.zip", archiveOLD = "old.zip",
                    targetFileNEW = tf$NEW, targetFileOLD = tf$OLD, destinationPath = dir, RTM = RTM,
                    disturbanceRateRelatesToBufferedArea = buffered, maskOutLinesFromPolys = mask,
                    disturbanceDT = dt, disturbanceList = layers)
}

test_that("rateInputIdentity changes with the URL, a prepared file, the template, the flags and the class mapping", {
  d <- withr::local_tempdir(); tf <- rcPrepared(d)
  base <- rcIdentity(d, tf)
  expect_true(validRateIdentity(base))
  expect_false(identical(base, rcIdentity(d, tf, urlNEW = "https://example.invalid/other.zip")))
  expect_false(identical(base, rcIdentity(d, tf, buffered = FALSE)))
  expect_false(identical(base, rcIdentity(d, tf, mask = FALSE)))
  bigRtm <- terra::rast(nrows = 2, ncols = 2, xmin = 0, xmax = 1, ymin = 0, ymax = 1, crs = "EPSG:4326")
  expect_false(identical(base, rcIdentity(d, tf, RTM = bigRtm)))
  expect_false(identical(base, rcIdentity(d, tf, dt = data.table::copy(rcDT)[, dataClass := "orig2"])))
  expect_identical(base, rcIdentity(d, tf))
  writeLines("changed", file.path(d, "polysOld.shp"))   # same names, dates and study area
  expect_false(identical(base, rcIdentity(d, tf)))
  # a changed sidecar file changes it too
  d2 <- withr::local_tempdir(); tf2 <- rcPrepared(d2); b2 <- rcIdentity(d2, tf2)
  writeLines("changed", file.path(d2, "lines2015.dbf"))
  expect_false(identical(b2, rcIdentity(d2, tf2)))
})

test_that("rateInputIdentity changes when a current disturbance layer changes (it enters the ECCC totals)", {
  testthat::skip_if_not_installed("anthroDisturbanceUtils")
  d <- withr::local_tempdir(); tf <- rcPrepared(d)
  base <- rcIdentity(d, tf)
  expect_identical(base, rcIdentity(d, tf))
  moreRoad <- rcLayers()
  extra <- terra::vect("POLYGON ((10 10, 10 400, 400 400, 400 10, 10 10))"); terra::crs(extra) <- "EPSG:3005"
  extra$Class <- "mining"
  moreRoad$mining$mining <- rbind(moreRoad$mining$mining, extra[, "Class"])
  expect_false(identical(base, rcIdentity(d, tf, layers = moreRoad)))
  relabelled <- rcLayers(); relabelled$mining$mining$Class <- "other"
  expect_false(identical(base, rcIdentity(d, tf, layers = relabelled)))
  # the layers are required: no list, no identity, no cache
  expect_null(suppressMessages(rcIdentity(d, tf, layers = NULL)))
})

test_that("rateInputIdentity needs the exact prepared target, not a same-stem sidecar or a file elsewhere", {
  d <- withr::local_tempdir(); tf <- rcPrepared(d)
  unlink(file.path(d, "polysOld.shp")); writeLines("sidecar only", file.path(d, "polysOld.dbf"))
  expect_message(id <- rcIdentity(d, tf), "polysOld.shp")
  expect_null(id)
  dir.create(file.path(d, "elsewhere")); writeLines("x", file.path(d, "elsewhere", "polysOld.shp"))
  expect_null(suppressMessages(rcIdentity(d, tf)))
  # two files of the same name in different folders: only the one named by the target counts
  d2 <- withr::local_tempdir(); tf2 <- rcPrepared(d2)
  for (sub in c("a", "b")) { dir.create(file.path(d2, sub)); writeLines(sub, file.path(d2, sub, "polysOld.shp")) }
  tf2$OLD[2] <- "a/polysOld.shp"; unlink(file.path(d2, "polysOld.shp"))
  id1 <- rcIdentity(d2, tf2)
  expect_true(validRateIdentity(id1))
  writeLines("changed", file.path(d2, "b", "polysOld.shp"))
  expect_identical(id1, rcIdentity(d2, tf2))
  writeLines("changed", file.path(d2, "a", "polysOld.shp"))
  expect_false(identical(id1, rcIdentity(d2, tf2)))
})

test_that("a template without cell values contributes its geometry and builds the key without a warning", {
  d <- withr::local_tempdir(); tf <- rcPrepared(d)
  empty <- terra::rast(nrows = 3, ncols = 3, xmin = 0, xmax = 1, ymin = 0, ymax = 1, crs = "EPSG:4326")
  expect_false(terra::hasValues(empty))
  expect_no_warning(id <- rcIdentity(d, tf, RTM = empty))
  expect_true(validRateIdentity(id))
  expect_false(identical(id, rcIdentity(d, tf)))      # geometry still distinguishes it
})

test_that("validRateIdentity needs the full schema with unique, non-missing names", {
  d <- withr::local_tempdir(); tf <- rcPrepared(d); id <- rcIdentity(d, tf)
  expect_true(validRateIdentity(id))
  expect_false(validRateIdentity(c(a = "x")))
  expect_false(validRateIdentity(id[names(id) != "layers"]))
  expect_false(validRateIdentity(id[!grepl("^prepared:", names(id))]))
  dup <- c(id, template = "again"); expect_false(validRateIdentity(dup))
  na <- id; names(na)[2] <- NA; expect_false(validRateIdentity(na))
})

test_that("rateInputIdentity is NULL, with a message naming the missing part, when an input is not prepared", {
  d <- withr::local_tempdir(); tf <- rcPrepared(d)
  unlink(file.path(d, "polysOld.shp"))
  expect_message(id <- rcIdentity(d, tf), "polysOld.shp")
  expect_null(id)
})

test_that("rateCachePath: shared helper, keyed on identity and aggregateSameDisturbances, never the old name", {
  d <- withr::local_tempdir(); tf <- rcPrepared(d); id <- rcIdentity(d, tf)
  sa <- rcStudyArea()
  p <- function(...) rateCachePath(d, "proportionTable_ECCC", "2010_2015", sa, id, FALSE, ...)
  base <- p()
  expect_false(identical(base, rateCachePath(d, "proportionTable_ECCC", "2010_2015", sa, id, TRUE)))
  expect_false(identical(base, rateCachePath(d, "proportionTable_ECCC", "2010_2015", rcStudyArea(2), id, FALSE)))
  id2 <- id; id2[["urlNEW"]] <- "https://example.invalid/other.zip"
  expect_false(identical(base, rateCachePath(d, "proportionTable_ECCC", "2010_2015", sa, id2, FALSE)))
  old <- file.path(d, paste0("proportionTable_ECCC_2010_2015_", digest::digest(sa), ".csv"))
  expect_false(identical(base, old))
  expect_message(none <- rateCachePath(d, "proportionTable_ECCC", "2010_2015", sa, NULL, FALSE), "not available")
  expect_null(none)
  expect_null(suppressMessages(rateCachePath(d, "x", "2010_2015", sa, c(a = NA_character_), FALSE)))
  expect_null(suppressMessages(rateCachePath(d, "x", "2010_2015", sa, unname(id), FALSE)))  # unnamed
})

# ---- calculateRate: both CSV branches -------------------------------------------------------------

rcParams <- function() data.table::data.table(dataName = "dn1", dataClass = "orig1", disturbanceType = "Generating",
                                              disturbanceOrigin = "orig1", disturbanceRate = NA_real_)

rcRun <- function(dir, identity, calls, branch, aggregate = FALSE, fail = FALSE) {
  fake <- function(...) {
    calls$n <- calls$n + 1L
    if (fail) stop("disturbanceInfoFromECCC must not be called on a cache hit")
    list(AD_changed = data.table::data.table(Class = "C1", yearOLD = 1, yearNEW = 3),
         proportionTable = data.table::data.table(dataClass = "orig1", proportionOfTotalDisturbance = 0.5))
  }
  cr <- withSubstituted(calculateRate, disturbanceInfoFromECCC = fake)
  suppressMessages(suppressWarnings(cr(
    disturbanceParameters = rcParams(), disturbanceDT = rcDT, disturbanceList = list(dn1 = list(orig1 = list("x"))),
    whichToUpdate = 1L, RTM = rcRtm(), diffYears = "2010_2015", destinationPath = dir,
    studyArea = rcStudyArea(), DisturbanceRate = NULL,
    totalDisturbanceRate = if (branch == "proportion") 10 else NULL,
    disturbanceRateRelatesToBufferedArea = TRUE, maskOutLinesFromPolys = TRUE,
    aggregateSameDisturbances = aggregate, archiveNEW = "new.zip", targetFileNEW = c("lines2015.shp", "polys2015.shp"),
    urlNEW = "https://example.invalid/new.zip", archiveOLD = "old.zip",
    targetFileOLD = c("linesOld.shp", "polysOld.shp"), urlOLD = "https://example.invalid/old.zip",
    inputIdentity = identity)))
}

for (branch in c("changed", "proportion")) local({
  branch <- branch
  # calculateRate consults the changed-area cache for every run and the proportions cache when a
  # totalDisturbanceRate is given, so both entries are seeded (and both must be keyed).
  seed <- function(d, id, aggregate = FALSE) {
    utils::write.csv(data.table::data.table(Class = "C1", yearOLD = 1, yearNEW = 3),
                     rateCachePath(d, "anthropogenicDisturbance_ECCC", "2010_2015", rcStudyArea(), id, aggregate))
    utils::write.csv(data.table::data.table(dataClass = "orig1", proportionOfTotalDisturbance = 0.5),
                     rateCachePath(d, "proportionTable_ECCC", "2010_2015", rcStudyArea(), id, aggregate))
  }

  test_that(paste0("calculateRate (", branch, " branch): same identity hits the cache; changed URL or prepared input recomputes"), {
    d <- withr::local_tempdir(); tf <- rcPrepared(d); id <- rcIdentity(d, tf)
    seed(d, id)
    calls <- new.env(); calls$n <- 0L
    rcRun(d, id, calls, branch, fail = TRUE)             # hit: the calculation would fail if called
    expect_equal(calls$n, 0L)
    rcRun(d, rcIdentity(d, tf, urlNEW = "https://example.invalid/changed.zip"), calls, branch)
    expect_equal(calls$n, 1L)                            # changed URL, same dates and study area
    writeLines("changed prepared input", file.path(d, "polysOld.shp"))
    rcRun(d, rcIdentity(d, tf), calls, branch)
    expect_equal(calls$n, 2L)                            # changed prepared digest, same dates and study area
    rcRun(d, id, calls, branch, aggregate = TRUE)        # aggregateSameDisturbances is part of the key
    expect_equal(calls$n, 3L)
  })

  test_that(paste0("calculateRate (", branch, " branch): a missing identity recomputes, says so, and writes nothing"), {
    d <- withr::local_tempdir(); tf <- rcPrepared(d); id <- rcIdentity(d, tf)
    seed(d, id)                                          # a valid entry exists, but must not be used
    before <- list.files(d)
    calls <- new.env(); calls$n <- 0L
    rcRun(d, NULL, calls, branch)
    expect_equal(calls$n, 1L)
    expect_equal(list.files(d), before)
  })
})

test_that("calculateRate says why the cache is skipped when the identity is missing", {
  d <- withr::local_tempdir(); calls <- new.env(); calls$n <- 0L
  fake <- function(...) { calls$n <- calls$n + 1L; list(AD_changed = data.table::data.table(Class = "C1", yearOLD = 1, yearNEW = 3)) }
  cr <- withSubstituted(calculateRate, disturbanceInfoFromECCC = fake)
  expect_message(suppressWarnings(cr(
    disturbanceParameters = rcParams(), disturbanceDT = rcDT, disturbanceList = list(dn1 = list(orig1 = list("x"))),
    whichToUpdate = 1L, RTM = rcRtm(), destinationPath = d, studyArea = rcStudyArea(), DisturbanceRate = NULL,
    totalDisturbanceRate = NULL, disturbanceRateRelatesToBufferedArea = TRUE, maskOutLinesFromPolys = TRUE,
    aggregateSameDisturbances = FALSE)), "identity of the rate inputs is not available")
  expect_equal(calls$n, 1L)
})

# ---- the ECCC helper: shared path for writes, error/warning handler on a local fixture ------------

rcEccc <- function(dir, identity, aggregate = FALSE, shrink = FALSE, quiet = TRUE, extra = list()) {
  sa <- vect('POLYGON ((0 0, 0 1000, 1000 1000, 1000 0, 0 0))'); terra::crs(sa) <- "EPSG:3005"
  rtm <- terra::rast(nrows = 10, ncols = 10, xmin = 0, xmax = 1000, ymin = 0, ymax = 1000, crs = "EPSG:3005")
  mk <- function(wkt, cls) { v <- terra::vect(wkt); terra::crs(v) <- "EPSG:3005"; v$Class <- cls; v }
  layers <- list(
    NEW_Lines = mk("LINESTRING (100 100, 900 100)", "Road"), OLD_Lines = mk("LINESTRING (100 100, 700 100)", "Road"),
    NEW_Polys = mk(if (shrink) "POLYGON ((100 90, 100 210, 250 210, 250 90, 100 90))"
                   else "POLYGON ((100 50, 100 250, 500 250, 500 50, 100 50))", "Settlements"),
    OLD_Polys = mk("POLYGON ((100 80, 100 220, 400 220, 400 80, 100 80))", "Settlements"))
  fakePrep <- function(url, archive, alsoExtract, studyArea, rasterToMatch, fun, targetFile, destinationPath) {
    tf <- tolower(basename(targetFile)); new <- grepl("new|2015", tf)
    if (grepl("lines", tf)) { if (new) layers$NEW_Lines else layers$OLD_Lines }
    else { if (new) layers$NEW_Polys else layers$OLD_Polys }
  }
  fn <- do.call(withSubstituted, c(list(disturbanceInfoFromECCC, prepInputs = fakePrep), extra))
  wrap <- if (quiet) function(x) suppressMessages(suppressWarnings(x)) else function(x) x
  wrap(fn(
    studyArea = sa, RTM = rtm, classesAvailable = data.table::data.table(classToSearch = c("Road", "Settlements"),
                                                                        dataClass = c("roadClass", "settleClass")),
    totalstudyAreaVAreaSqKm = 1, disturbanceList = list(), diffYears = "2010_2015", destinationPath = dir,
    bufferedDisturbances = FALSE, maskOutLinesFromPolys = FALSE, aggregateSameDisturbances = aggregate,
    inputIdentity = identity))
}

test_that("disturbanceInfoFromECCC writes under the keyed paths only, and skips writes without an identity", {
  testthat::skip_if_not_installed("anthroDisturbanceUtils")
  d <- withr::local_tempdir(); tf <- rcPrepared(d); id <- rcIdentity(d, tf)
  before <- list.files(d)
  res <- rcEccc(d, id)
  written <- setdiff(list.files(d), before)
  expect_length(written, 2L)
  expect_true(all(grepl("^(anthropogenicDisturbance|proportionTable)_ECCC_2010_2015_[0-9a-f]{32}\\.csv$", written)))
  expect_setequal(basename(res$files), written)
  # nothing under the old names (digest(studyArea) of any SpatVector)
  sa <- vect('POLYGON ((0 0, 0 1000, 1000 1000, 1000 0, 0 0))'); terra::crs(sa) <- "EPSG:3005"
  old <- paste0(c("anthropogenicDisturbance_ECCC_2010_2015_", "proportionTable_ECCC_2010_2015_"), digest::digest(sa), ".csv")
  expect_false(any(file.exists(file.path(d, old))))
  # no identity: nothing is written at all
  d2 <- withr::local_tempdir()
  res2 <- rcEccc(d2, NULL)
  expect_length(list.files(d2), 0L)
  expect_true(is.data.frame(res2$proportionTable))
})

test_that("disturbanceInfoFromECCC warns about reducing classes, drops them, and wraps a failure in that branch", {
  testthat::skip_if_not_installed("anthroDisturbanceUtils")
  d <- withr::local_tempdir(); tf <- rcPrepared(d); id <- rcIdentity(d, tf)
  ws <- character(0)
  res <- withCallingHandlers(
    suppressMessages(rcEccc(d, id, shrink = TRUE, quiet = FALSE)),
    warning = function(w) { ws <<- c(ws, conditionMessage(w)); invokeRestart("muffleWarning") })
  expect_true(any(grepl("are reducing", ws)))
  expect_true(any(grepl("settleClass", ws)))
  pt <- res$proportionTable
  expect_false("settleClass" %in% pt$dataClass)            # the reducing class does not survive
  expect_setequal(pt$dataClass, "roadClass")
  expect_true(all(pt$proportionAreaSqKmChangedPerYear >= 0))
  expect_length(res$files, 2L)
  # a failure inside that branch is reported by the targeted wrapper error
  boom <- function(...) { m <- paste(..., collapse = ""); if (grepl("are reducing", m)) stop("injected failure") }
  expect_error(rcEccc(d, id, shrink = TRUE, quiet = FALSE, extra = list(warning = boom)),
               "error in getting disturbance data \\(checking for reducing disturbances\\): injected failure")
})
