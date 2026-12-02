# integrationSchemas

Schemas and validators for the objects shared between swappable forest harvest
planners, growth models and fire models. The package depends only on
`data.table` and `terra`; it has no LandR dependency. Each schema has a
constructor (where it applies) and a `validate*()` function that returns its
input invisibly or stops with a message naming the column or rule broken.

## standInventory

A `data.table`, one row per forested pixel. Columns beyond these are allowed.
`validateStandInventory(x, template = NULL)`.

| Column | Class | Meaning | NA allowed |
|---|---|---|---|
| `pixelIndex` | integer | Cell number on the template grid; unique, >= 1 | no |
| `standID` | integer | Stand identifier | no |
| `year` | integer | Simulation year of the table; one value only | no |
| `age` | numeric | Stand age (years), >= 0 | yes |
| `yearsSinceDisturbance` | integer | Years since the last stand-replacing disturbance recorded in the run, >= 0; NA = none recorded since the run started | yes |
| `leadingSpecies` | character | Leading species | yes |
| `stratum` | character | Stratum label | yes |
| `curveID` | character | Yield curve identifier | yes |
| `volume` | numeric | Merchantable volume, >= 0 | yes |

## thlb

A single-layer `SpatRaster` on the template grid. `validateThlb(thlb, template)`.

| Item | Class | Meaning | NA allowed |
|---|---|---|---|
| cell value | numeric | Fraction of the pixel available for harvest, in [0, 1] | yes |

## harvestConstraints

A list from `newHarvestConstraints(zones, rules)`, checked by
`validateHarvestConstraints(x, template)`. `zones` is a multi-layer
`SpatRaster` on the template grid, one uniquely named layer per zone, with
value 1 inside the zone and `NA` outside. `rules` is a `data.table` with one
row per rule; a zone may have several rules, and every zone layer needs one.
With `zones = NULL` the rules table must be empty. Columns beyond these are
allowed.

| Column | Class | Meaning | NA rule |
|---|---|---|---|
| `ruleID` | character | Unique rule identifier | never NA or empty |
| `zoneLayer` | character | Name of the zone layer the rule applies to | never NA |
| `type` | character | Rule type, from `harvestConstraintTypes()` | never NA |
| `category` | character | Open vocabulary used to select rules; suggested: `protected`, `oldGrowth`, `deferral`, `wildlife`, `visual`, `watershed`, `user` | never NA or empty |
| `minAge` | numeric | Minimum harvest age of each pixel (years), > 0 and finite | set for `minAge`, NA otherwise |
| `maxShare` | numeric | Largest share of the zone allowed below `belowAge`, in (0, 1] | set for `maxShareBelowAge`, NA otherwise |
| `belowAge` | numeric | Age threshold (years), > 0 and finite | set for `maxShareBelowAge`, NA otherwise |
| `rotationAge` | numeric | Rotation of the zone (years), > 0 and finite | set for `rotation`, NA otherwise |
| `source` | character | Where the rule came from (for BC, the catalogue layer name) | never NA or empty |

Rule types (`harvestConstraintTypes()`):

| Type | Class | Parameters | Meaning |
|---|---|---|---|
| `noHarvest` | pixel | none | No harvest in the zone |
| `minAge` | pixel | `minAge` | Pixels in the zone younger than `minAge` are not harvested |
| `maxShareBelowAge` | zone | `maxShare`, `belowAge` | At most `maxShare` of the zone may be younger than `belowAge` |
| `rotation` | zone | `rotationAge` | The zone is harvested on a rotation of `rotationAge` years (e.g. a conditional-harvest wildlife range) |

`minAge` is an age floor on each pixel; it does not set a rotation. A source
rule that gives a rotation for a zone is a `rotation` rule.

### Adding a rule type

Add one row to the registry in `harvestConstraintTypes()` (type, class, the
names of its parameter columns, a description) and add each new parameter
column, as a numeric column that is `NA` for the other types. Optionally add
an entry for each new parameter to the internal value-domain table
(`.harvestConstraintParamDomains`); a parameter without an entry is only
required to be numeric and non-`NA` where its type needs it. The validator
reads the required and forbidden parameter columns from the registry, so it
needs no other change. Planners declare which types they support.

For example, `rotation` was added as one registry row (`type = "rotation"`,
`class = "zone"`, `params = "rotationAge"`), the numeric column `rotationAge`
in `harvestConstraintRuleColumns()`, and a value-domain entry (> 0, finite).
Adding a column is a schema change for producers: every producer must then
emit the new column (as `NA_real_` where unused).

Producers fill unused numeric parameters with `NA_real_`, not a logical `NA`
(the validator requires numeric columns).

## Producers and consumers

| Object | Produced by | Read by |
|---|---|---|
| `standInventory` | `standInventory_LandR` (later `standInventory_WS3`) | harvest planners, growth models |
| `thlb` | `harvestConstraints_BC` (BC; other provinces later) | harvest planners |
| `harvestConstraints` | `harvestConstraints_BC` (BC; other provinces later) | harvest planners |

Harvest planners are `simpleHarvestPlanning` and, later, `biomass_ws3Harvest`.
Producers drop zones with no pixel: a zone layer that is all `NA` is rejected.
