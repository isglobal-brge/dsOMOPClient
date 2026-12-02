# Inspect Circe exchange coverage

The matrix distinguishes import, legacy export and native export.
Conditional support requires protected typed equivalents for every
clause. Native export handles Circe-compatible operators; other native
estimands are refused. Inspection never executes a recipe or queries a
server.

## Usage

``` r
recipe_circe_support()
```

## Value

A static data frame of construct, import, legacy\_export,
native\_export, conditions, reason\_code, remedy and adapter\_version.
