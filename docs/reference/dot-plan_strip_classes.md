<div id="main" class="col-md-9" role="main">

# Strip S3 classes from a plan for clean serialization

<div class="ref-description section level2">

Recursively drops every S3 class (e.g. `omop_plan`, `omop_feature_spec`,
`omop_temporal_spec`) so the structure serializes to plain JSON/YAML
mappings and arrays. The data itself is untouched. Mirrors
`.recipe_strip_classes`.

</div>

<div class="section level2">

## Usage

<div class="sourceCode">

``` r
.plan_strip_classes(x)
```

</div>

</div>

<div class="section level2">

## Arguments

-   x:

    Any object.

</div>

<div class="section level2">

## Value

`x` with nested lists reduced to plain lists.

</div>

</div>
