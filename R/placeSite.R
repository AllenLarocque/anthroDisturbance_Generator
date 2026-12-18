# Is a generated site of `area` placed when `missing` area is still needed to meet the target? A site
# that fits always is. A larger one is placed, at full size, with probability missing / area: the area
# added is then `missing` on average, so the target is met over many steps or replicates without sites
# that are cut to the missing area.
placeSite <- function(area, missing) {
  area <= missing || stats::rbinom(1, size = 1, prob = missing / area) == 1
}
