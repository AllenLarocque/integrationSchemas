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
