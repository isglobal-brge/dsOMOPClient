<div id="main" class="col-md-9" role="main">

# Create a new extraction plan

<div class="ref-description section level2">

Initialises an empty `omop_plan` object that serves as the container for
cohort definitions, output specifications, and plan-wide options. Build
up the plan by piping it through `ds.omop.plan.*` helpers such as
`ds.omop.plan.cohort`, `ds.omop.plan.baseline`, and
`ds.omop.plan.events`.

</div>

<div class="section level2">

## Usage

<div class="sourceCode">

``` r
ds.omop.plan()
```

</div>

</div>

<div class="section level2">

## Value

An `omop_plan` object (a list with class `c("omop_plan", "list")`)
containing empty slots for cohort, anchor, outputs, and options.

</div>

<div class="section level2">

## See also

<div class="dont-index">

`ds.omop.plan.execute`, `print.omop_plan`

</div>

</div>

<div class="section level2">

## Examples

<div class="sourceCode">

``` r
if (FALSE) { # \dontrun{
plan <- ds.omop.plan()
plan <- ds.omop.plan.cohort(plan, cohort_definition_id = 1)
plan <- ds.omop.plan.baseline(plan)
} # }
```

</div>

</div>

</div>
