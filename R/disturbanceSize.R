#' Parse a `disturbanceSize` entry without evaluating it
#'
#' `disturbanceSize` is stored as text (a number, or the truncated-normal call that
#' `calculateSize()` writes). It is parsed once, validated against a closed grammar, and
#' returned as a list of numbers. Nothing in the text is ever evaluated as code.
#'
#' Accepted: a finite positive number; or exactly one call to `msm::rtnorm` or `rtnorm` whose
#' arguments are numeric literals (a unary minus is allowed), positional or named, matched
#' with `match.call()` to the formals `n, mean, sd, lower, upper`. Names must be exact (no
#' partial names, no unknown names, no duplicates). `n` must be 1; `n` is required (omitted `mean`, `sd`, `lower`, `upper` keep the `msm::rtnorm` defaults 0, 1,
#' -Inf, Inf); `mean`, `lower` and `upper` must be finite where given; the effective `sd` must be finite and
#' positive; `lower` must not exceed `upper`.
#'
#' @param x The `disturbanceSize` entry (character or numeric, length 1).
#' @param class Name of the disturbance class, used in error messages.
#' @return A list with `type` (`"fixed"` or `"rtnorm"`) and the numeric arguments.
#' @keywords internal
parseDisturbanceSize <- function(x, class = NA_character_) {
  where <- if (length(class) == 1L && !is.na(class)) paste0(" (disturbance class '", class, "')") else ""
  bad <- function(why) {
    stop("Invalid disturbanceSize", where, ": ", why, ". Allowed: a positive number, or one call ",
         "`rtnorm(n = 1, mean, sd, lower, upper)` / `msm::rtnorm(...)` with numeric literal arguments.",
         call. = FALSE)
  }
  if (length(x) != 1L) bad("it must have length 1")
  if (is.numeric(x)) {
    if (!is.finite(x) || x <= 0) bad("a number must be finite and positive")
    return(list(type = "fixed", value = as.numeric(x)))
  }
  if (!is.character(x) || is.na(x)) bad("it is missing or not text")
  exprs <- tryCatch(parse(text = x, keep.source = FALSE), error = function(e) NULL)
  if (is.null(exprs)) bad(paste0("'", x, "' cannot be parsed"))
  if (length(exprs) != 1L) bad(paste0("'", x, "' must be exactly one expression"))
  e <- exprs[[1L]]

  # A numeric literal, with an optional unary minus. Anything else is rejected, never evaluated.
  literal <- function(a) {
    if (is.numeric(a) && length(a) == 1L) return(as.numeric(a))
    if (is.call(a) && identical(a[[1L]], as.name("-")) && length(a) == 2L &&
        is.numeric(a[[2L]]) && length(a[[2L]]) == 1L) return(-as.numeric(a[[2L]]))
    NULL
  }

  v <- literal(e)
  if (!is.null(v)) {
    if (!is.finite(v) || v <= 0) bad("a number must be finite and positive")
    return(list(type = "fixed", value = v))
  }

  if (!is.call(e)) bad(paste0("'", x, "' is not a number or an rtnorm call"))
  fn <- e[[1L]]
  isRtnorm <- identical(fn, as.name("rtnorm")) ||
    (is.call(fn) && identical(fn[[1L]], as.name("::")) && length(fn) == 3L &&
       identical(fn[[2L]], as.name("msm")) && identical(fn[[3L]], as.name("rtnorm")))
  if (!isRtnorm) bad(paste0("'", x, "' is not a number or a call to rtnorm / msm::rtnorm"))

  formalsDef <- function(n, mean, sd, lower, upper) NULL
  argNames <- names(e)[-1L]
  if (is.null(argNames)) argNames <- rep("", length(e) - 1L)
  given <- argNames[nzchar(argNames)]
  if (!all(given %in% names(formals(formalsDef)))) {
    bad(paste0("unknown or partial argument name(s): ", paste(setdiff(given, names(formals(formalsDef))), collapse = ", ")))
  }
  if (anyDuplicated(given)) bad("duplicated argument name")
  matched <- tryCatch(match.call(formalsDef, e), error = function(err) NULL)
  if (is.null(matched)) bad("the arguments do not match n, mean, sd, lower, upper")
  args <- as.list(matched)[-1L]
  vals <- lapply(args, literal)
  if (any(vapply(vals, is.null, logical(1)))) {
    bad("every argument must be a numeric literal (no calls, symbols or other expressions)")
  }
  vals <- vapply(vals, identity, numeric(1))
  if (!"n" %in% names(vals)) bad("argument 'n' is required")
  if (!is.finite(vals[["n"]])) bad("n must be finite (and equal to 1)")
  if (vals[["n"]] != 1) bad("n must be 1")
  # omitted mean, sd, lower, upper keep msm::rtnorm's defaults (0, 1, -Inf, Inf)
  mean <- if ("mean" %in% names(vals)) vals[["mean"]] else 0
  sd <- if ("sd" %in% names(vals)) vals[["sd"]] else 1
  lower <- if ("lower" %in% names(vals)) vals[["lower"]] else -Inf
  upper <- if ("upper" %in% names(vals)) vals[["upper"]] else Inf
  if (!is.finite(mean)) bad("mean must be finite")
  if (!is.finite(sd) || sd <= 0) bad("sd must be finite and positive")
  if ("lower" %in% names(vals) && !is.finite(lower)) bad("lower must be finite when given")
  if ("upper" %in% names(vals) && !is.finite(upper)) bad("upper must be finite when given")
  if (lower > upper) bad("lower must not be larger than upper")
  list(type = "rtnorm", mean = mean, sd = sd, lower = lower, upper = upper)
}

#' Draw one disturbance size from a parsed `disturbanceSize`
#'
#' Explicit dispatch to `msm::rtnorm`; never `eval()`.
#'
#' @param spec Output of [parseDisturbanceSize()].
#' @param class Name of the disturbance class, used in error messages.
#' @return One finite, positive number (m2).
#' @keywords internal
drawDisturbanceSize <- function(spec, class = NA_character_) {
  out <- if (identical(spec$type, "fixed")) {
    spec$value
  } else {
    msm::rtnorm(1, mean = spec$mean, sd = spec$sd, lower = spec$lower, upper = spec$upper)
  }
  if (length(out) != 1L || !is.finite(out) || out <= 0) {
    stop("disturbanceSize", if (!is.na(class)) paste0(" (disturbance class '", class, "')"),
         " produced a value that is not a single finite positive number.", call. = FALSE)
  }
  out
}
