<div id="main" class="col-md-9" role="main">

# Translate a recipe index-relative window to a Circe StartWindow

<div class="ref-description section level2">

Recipe windows are `list(start, end)` day offsets relative to the index
date. Circe expresses each endpoint as `list(Days, Coeff)` where `Coeff`
is -1 (before index) or 1 (after). Day 0 uses Coeff 1.

</div>

<div class="section level2">

## Usage

<div class="sourceCode">

``` r
.circe_window_from_recipe(window)
```

</div>

</div>

</div>
