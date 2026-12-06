<div id="main" class="col-md-9" role="main">

# Build the exact schema and semantic dependency manifest for a plan

<div class="ref-description section level2">

The manifest is deliberately data-independent. It captures every source
table/column used implicitly by filters, cohort materialisation,
longitudinal grains, feature reductions, derived variables, vocabulary
expansion and output formatting. It is the contract bound by plan
harmonization.

</div>

<div class="section level2">

## Usage

<div class="sourceCode">

``` r
.plan_dependency_manifest(plan)
```

</div>

</div>

<div class="section level2">

## Arguments

-   plan:

    An `omop_plan`.

</div>

<div class="section level2">

## Value

A list with `tables`, `needs_vocabulary_identity`, and semantic `issues`
that cannot be harmonized safely.

</div>

</div>
