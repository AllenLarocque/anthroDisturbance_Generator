# Count live calls to browser() or base::browser() in parsed code, however deeply nested
# (arguments, function bodies, formals' defaults). Comments and strings are not code.
findBrowserCalls <- function(exprs) {
  isBrowser <- function(head) identical(head, as.name("browser")) ||
    (is.call(head) && length(head) == 3L && identical(head[[1]], as.name("::")) &&
       identical(head[[2]], as.name("base")) && identical(head[[3]], as.name("browser")))
  n <- 0L
  walk <- function(e) {
    if (is.call(e)) {
      if (isBrowser(e[[1]])) n <<- n + 1L
      for (a in as.list(e)) if (!missing(a)) walk(a)
    } else if (is.pairlist(e)) {
      for (a in as.list(e)) if (!missing(a)) walk(a)
    }
  }
  for (e in exprs) walk(e)
  n
}
