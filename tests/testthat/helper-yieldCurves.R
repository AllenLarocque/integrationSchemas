# Two curves x ages 0, 10, 20, with an extra column (lowConfidence).
toyYieldCurves <- function() {
  data.table::data.table(
    curveID = rep(c("c1", "c2"), each = 3L),
    age = rep(c(0L, 10L, 20L), 2L),
    volume = c(0, 50, 120, 0, 40, 90),
    biomass = c(0, 30, 60, NA, NA, NA),
    source = rep(c("toy 1.0", "toy 2.0"), each = 3L),
    volumeTotal = NA_real_,
    native = rep(c("biomass", "volume"), each = 3L),
    conversion = rep(c("Boudewyn2007/CBMutils", "none"), each = 3L),
    utilisation = "12.5/10/30",
    volumeBasis = rep(c("gross", "net"), each = 3L),
    lowConfidence = FALSE
  )
}
