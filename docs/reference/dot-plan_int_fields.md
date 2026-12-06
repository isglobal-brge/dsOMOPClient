<div id="main" class="col-md-9" role="main">

# Integer field names that must survive a plan round-trip

<div class="ref-description section level2">

JSON/YAML parsing loses the integer/double distinction and turns short
atomic vectors into lists of scalars. These are the plan fields the
builders store as integers (concept ids, cohort ids, offsets, bin
geometry); `.plan_restore` coerces them back so a save/load/execute
round-trip sends the server the identical payload.

</div>

<div class="section level2">

## Usage

<div class="sourceCode">

``` r
.plan_int_fields
```

</div>

</div>

<div class="section level2">

## Format

An object of class `character` of length 17.

</div>

</div>
