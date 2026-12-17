# Weights for siting by probability (siteSelectionAsDistributing): one row per rank, i.e. per value of
# `Potential`, with its probability `probPoly`.

# Weight of each rank from the existing features of the class: their area in that rank (lines and points
# with a 3 m buffer). `potential` is the layer BEFORE the existing disturbances are masked from it; in
# the masked layer there is no existing feature left to weigh. No rows when no feature is on potential.
historicalRankWeights <- function(existing, potential) {
  none <- data.table::data.table(Potential = numeric(0), probPoly = numeric(0))
  if (!inherits(existing, "SpatVector") || nrow(existing) == 0L) return(none)
  inRank <- terra::intersect(existing[, 0], potential[, "Potential"])
  if (nrow(inRank) == 0L) return(none)
  if (terra::geomtype(inRank)[1] != "polygons") inRank <- terra::buffer(inRank, width = 3)
  inRank <- terra::aggregate(inRank, by = "Potential", dissolve = TRUE, count = FALSE)
  area <- terra::expanse(inRank, unit = "m", transform = FALSE)
  data.table::data.table(Potential = inRank$Potential, probPoly = area / sum(area))
}

# Limit the weights to the ranks that still have free area, and normalise. No rows when none of these
# has a weight above zero.
limitRankWeights <- function(weights, freeRanks) {
  keep <- weights[["Potential"]] %in% freeRanks & weights[["probPoly"]] > 0
  data.table::data.table(Potential = weights[["Potential"]][keep],
                         probPoly = weights[["probPoly"]][keep] / sum(weights[["probPoly"]][keep]))
}
