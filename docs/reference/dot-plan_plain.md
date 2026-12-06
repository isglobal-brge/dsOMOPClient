<div id="main" class="col-md-9" role="main">

# Portable plain-list representation of a plan

<div class="ref-description section level2">

Produces the version-tagged, class-free list that `ds.omop.plan.save`
serializes. Preserves every field an `omop_plan` carries (`cohort`,
`anchor`, `outputs` with their nested `filters$custom` and/or trees,
`concept_set`, `time_window`, representation `format`s, and `options`).

</div>

<div class="section level2">

## Usage

<div class="sourceCode">

``` r
.plan_plain(plan)
```

</div>

</div>

<div class="section level2">

## Arguments

-   plan:

    An `omop_plan` object.

</div>

<div class="section level2">

## Value

A plain list with a `version` tag and the plan fields.

</div>

</div>
