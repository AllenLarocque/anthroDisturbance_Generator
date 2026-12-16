#' Validate `.baseSeed` for a set of simulation times
#'
#' The seed of an event at time `t` is `as.integer(.baseSeed * 1000 + t)`. That is only a distinct,
#' reproducible seed when `.baseSeed` is a finite whole number >= 1, every `t` is whole, and every
#' seed is an integer other than the reserved `NA_integer_` (so within `+-.Machine$integer.max`).
#' `as.integer()` would otherwise return `NA`, which `set.seed()` refuses.
#' Only a scalar `NA` means "no seeding" (the caller handles that); `NaN` and other
#' non-numbers are errors here.
#'
#' @param baseSeed Value of the `.baseSeed` parameter.
#' @param times Simulation times the seed will be used at.
#' @return `invisible(TRUE)`; an error otherwise.
#' @keywords internal
checkBaseSeed <- function(baseSeed, times) {
  bad <- function(why) stop("Parameter .baseSeed (", format(baseSeed), ") ", why, call. = FALSE)
  if (!is.numeric(baseSeed) || length(baseSeed) != 1L || !is.finite(baseSeed)) {
    bad("must be a single finite number (only NA switches seeding off)")
  }
  if (baseSeed != round(baseSeed)) bad("must be a whole number")
  if (baseSeed < 1) bad("must be at least 1")
  if (!is.numeric(times) || length(times) == 0L || !all(is.finite(times)) || any(times != round(times))) {
    notWhole <- if (is.numeric(times)) unique(times[!is.finite(times) | times != round(times)]) else times
    stop("Parameter .baseSeed is set, so every event time must be a whole number; got ",
         paste(format(notWhole), collapse = ", "),
         ". Check the simulation start and end, runInterval, .plotInitialTime and .plotInterval.",
         call. = FALSE)
  }
  seeds <- baseSeed * 1000 + range(times)
  if (seeds[2] > .Machine$integer.max || seeds[1] < -.Machine$integer.max) {
    bad(paste0("gives event seeds outside the integer range (", format(seeds[1]), " to ", format(seeds[2]),
               "; limit +-", .Machine$integer.max, "); use .baseSeed <= ",
               floor((.Machine$integer.max - max(times)) / 1000)))
  }
  invisible(TRUE)
}

#' Times at which this module's events can fire between `start` and `end`
#'
#' The generator events recur every `runInterval` from `start`; the plot event starts at
#' `plotInitialTime` and recurs every `plotInterval` when that is not `NA`. Used at init to check
#' the whole schedule before anything is generated.
#' @keywords internal
baseSeedSchedule <- function(start, end, runInterval, plotInitialTime, plotInterval) {
  every <- function(from, by) {
    if (is.na(from) || from > end) return(numeric(0))
    if (is.na(by) || !is.finite(by) || by <= 0) return(from)
    seq(from, end, by = by)
  }
  sort(unique(c(start, every(start, runInterval), every(plotInitialTime, plotInterval))))
}
