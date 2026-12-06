<div id="main" class="col-md-9" role="main">

# Set plan-wide options

<div class="ref-description section level2">

Configures global options that apply to all outputs in the plan. Only
non-NULL arguments are updated; existing option values are preserved for
omitted arguments.

</div>

<div class="section level2">

## Usage

<div class="sourceCode">

``` r
ds.omop.plan.options(
  plan,
  translate_concepts = NULL,
  block_sensitive = NULL,
  factor_concepts = NULL
)
```

</div>

</div>

<div class="section level2">

## Arguments

-   plan:

    An `omop_plan` object.

-   translate_concepts:

    Logical; chooses concept factor labels: vocabulary names when
    `TRUE`, decimal ID strings when `FALSE`. Concept columns always have
    shared factor levels across retained servers.

-   block_sensitive:

    Logical; if `TRUE`, sensitive columns (e.g. exact dates, free-text
    notes) are excluded from outputs.

-   factor_concepts:

    Logical; `TRUE` remains accepted. Since 2.10.6, concept IDs are
    always categories and `FALSE` is rejected. Discovery uses
    DataSHIELD's factor-level rule; a refusal prevents publication.

</div>

<div class="section level2">

## Value

The modified `omop_plan` with updated options.

</div>

<div class="section level2">

## See also

<div class="dont-index">

`ds.omop.plan`, `ds.omop.plan.execute`

</div>

</div>

<div class="section level2">

## Examples

<div class="sourceCode">

``` r
if (FALSE) { # \dontrun{
plan <- ds.omop.plan()
plan <- ds.omop.plan.options(plan,
  translate_concepts = TRUE,
  block_sensitive = TRUE,
  factor_concepts = TRUE
)
} # }
```

</div>

</div>

</div>
