# integrationSchemas 0.4.0

* New `yieldCurves` schema: a long table of yield curves, one row per curve and
  stand age, that curve providers create and harvest planners read, so a source
  of curves can be swapped. `yieldCurvesColumns()`, `newYieldCurves()` and
  `validateYieldCurves()` follow the stand inventory functions. Columns:
  `curveID`, `age`, `volume`, `biomass`, `source`, `volumeTotal`, `native`,
  `conversion`, `utilisation` and `volumeBasis`. Columns beyond these are
  allowed. No existing schema changed.

# integrationSchemas 0.3.0

* New stand inventory column `yearsSinceDisturbance` (integer, after `age`):
  years since the last stand-replacing disturbance recorded in the run. `NA`
  means none was recorded since the run started; otherwise it must be >= 0.
  It lets a consumer tell a young stand that was disturbed in the run from one
  that was young at the start.
* Behaviour change: producers must add the column; inventory tables without it
  (or with a non-integer one) now fail validation. `newStandInventory()`
  includes it.

# integrationSchemas 0.2.0

* New rule type `rotation` (class `zone`, parameter `rotationAge`): the zone is
  harvested on a rotation of `rotationAge` years, e.g. a conditional-harvest
  wildlife range. Use it, not `minAge`, when the source rule gives a rotation.
* New rule column `rotationAge` (numeric, > 0 and finite for `rotation` rules,
  `NA` for every other type). Producers must add it; rule tables without it
  now fail validation.
* The `minAge` description states its literal meaning: pixels in the zone
  younger than `minAge` are not harvested.

# integrationSchemas 0.1.0

First release.

* `standInventoryColumns()`, `newStandInventory()`, `validateStandInventory()`:
  the stand inventory table.
* `validateThlb()`: the timber harvesting land base raster.
* `harvestConstraintTypes()`, `harvestConstraintRuleColumns()`,
  `newHarvestConstraints()`, `validateHarvestConstraints()`: harvest constraint
  zones and rules, with a rule-type registry.
