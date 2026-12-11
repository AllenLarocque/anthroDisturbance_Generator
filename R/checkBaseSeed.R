#' Validate `.baseSeed` for the simulation times `from` to `to`
#'
#' The seed of an event at time `t` is `as.integer(.baseSeed * 1000 + t)`. That is only a distinct,
#' reproducible seed when `.baseSeed` is a finite whole number >= 1, `t` is whole, and the product
#' fits in an integer (`as.integer()` would otherwise return `NA` and `set.seed(NA)` would silently
#' draw a random seed).
#'
#' @param baseSeed Value of the `.baseSeed` parameter (not `NA`).
#' @param from,to First and last simulation time the seeds will be used for.
#' @return `invisible(TRUE)`; an error otherwise.
#' @keywords internal
checkBaseSeed <- function(baseSeed, from, to) {
  bad <- function(why) stop("Parameter .baseSeed (", format(baseSeed), ") ", why, call. = FALSE)
  if (!is.numeric(baseSeed) || length(baseSeed) != 1L || !is.finite(baseSeed)) bad("must be a single finite number or NA")
  if (baseSeed != round(baseSeed)) bad("must be a whole number")
  if (baseSeed < 1) bad("must be at least 1")
  times <- c(from, to)
  if (!all(is.finite(times)) || any(times != round(times))) {
    stop("Parameter .baseSeed is set, so simulation times must be whole numbers (got ",
         paste(format(times), collapse = " and "), ").", call. = FALSE)
  }
  if (baseSeed * 1000 + max(times) > .Machine$integer.max) {
    bad(paste0("is too large: .baseSeed * 1000 + ", format(max(times)), " exceeds .Machine$integer.max (",
               .Machine$integer.max, "); use .baseSeed <= ",
               floor((.Machine$integer.max - max(times)) / 1000)))
  }
  invisible(TRUE)
}
