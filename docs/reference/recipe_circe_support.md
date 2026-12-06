<div id="main" class="col-md-9" role="main">

# Inspect Circe exchange coverage

<div class="ref-description section level2">

The matrix distinguishes import, legacy export and native export.
Conditional support requires protected typed equivalents for every
clause. Native export handles Circe-compatible operators; other native
estimands are refused. Inspection never executes a recipe or queries a
server.

</div>

<div class="section level2">

## Usage

<div class="sourceCode">

``` r
recipe_circe_support()
```

</div>

</div>

<div class="section level2">

## Value

A static data frame of construct, import, legacy_export, native_export,
conditions, reason_code, remedy and adapter_version.

</div>

</div>
