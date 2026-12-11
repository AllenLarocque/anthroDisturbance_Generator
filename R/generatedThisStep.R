# Generated deltas. A logical column `generatedThisStep` marks, at the point of production, the
# features the generator created in the current step (TRUE) and the retained existing layer (FALSE).
# Connecting uses only TRUE rows as origins, and the merge keeps the column so a converter can take
# only the TRUE rows. Rows of earlier steps are always FALSE after the merge.

# Set the column on a SpatVector (other objects are returned unchanged).
setGeneratedThisStep <- function(x, value) {
  if (!inherits(x, "SpatVector")) return(x)
  x[["generatedThisStep"]] <- rep(isTRUE(value), nrow(x)) # rep(): a 0-row SpatVector rejects a scalar
  x
}

# Origins for Connecting: when the layer carries the column, only its TRUE rows. A layer without the
# column (a raster, or a layer not fed by the Generating step) is returned unchanged.
keepGeneratedThisStep <- function(x) {
  if (!inherits(x, "SpatVector") || !"generatedThisStep" %in% names(x)) return(x)
  keep <- x[["generatedThisStep"]][[1]] %in% TRUE
  x[keep, ]
}

# Align the past and the current layer of a merge. The past layer is FALSE throughout; when either
# layer carries the column, both do (a missing column is FALSE). Neither carrying it: unchanged.
alignGeneratedThisStep <- function(past, curr) {
  has <- function(x) inherits(x, "SpatVector") && "generatedThisStep" %in% names(x)
  if (!has(past) && !has(curr)) return(list(past = past, curr = curr))
  if (inherits(past, "SpatVector")) past <- setGeneratedThisStep(past, FALSE)
  if (inherits(curr, "SpatVector") && !has(curr)) curr <- setGeneratedThisStep(curr, FALSE)
  list(past = past, curr = curr)
}

# Clear the flag on every vector layer of a cumulative disturbance list (start of a generation tick),
# so a layer that no update touches never keeps the flag of an earlier step. The per-year snapshots
# published in currentDisturbanceLayer are separate objects and are not changed.
clearGeneratedThisStep <- function(disturbanceList) {
  lapply(disturbanceList, function(sector) {
    if (!is.list(sector)) return(sector)
    lapply(sector, function(lay) {
      if (inherits(lay, "SpatVector") && "generatedThisStep" %in% names(lay)) setGeneratedThisStep(lay, FALSE) else lay
    })
  })
}
