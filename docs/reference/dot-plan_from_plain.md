<div id="main" class="col-md-9" role="main">

# Reconstruct an omop_plan from its plain representation

<div class="ref-description section level2">

Inverse of `.plan_plain`: applies `.plan_restore` to recover atomic
vectors and integer types, then re-stamps the `omop_plan` class so
`ds.omop.plan.execute` accepts the result unchanged.

</div>

<div class="section level2">

## Usage

<div class="sourceCode">

``` r
.plan_from_plain(data)
```

</div>

</div>

<div class="section level2">

## Arguments

-   data:

    A parsed plain plan (from JSON or YAML).

</div>

<div class="section level2">

## Value

An `omop_plan` object.

</div>

</div>
