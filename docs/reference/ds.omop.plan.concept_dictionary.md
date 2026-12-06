<div id="main" class="col-md-9" role="main">

# Add a concept dictionary output to the plan

<div class="ref-description section level2">

Scans other outputs in the plan for concept IDs and produces a lookup
table with concept names, domains, vocabulary IDs, and which outputs
reference each concept. Useful for labelling concept ID factors in other
output tables into human-readable labels.

</div>

<div class="section level2">

## Usage

<div class="sourceCode">

``` r
ds.omop.plan.concept_dictionary(
  plan,
  source_outputs = NULL,
  name = "concept_dictionary"
)
```

</div>

</div>

<div class="section level2">

## Arguments

-   plan:

    An `omop_plan` object.

-   source_outputs:

    Character vector; names of outputs to scan for concept IDs. If
    `NULL` (the default), all non-dictionary outputs in the plan are
    scanned.

-   name:

    Character; output name used as a key in the plan's outputs list.

</div>

<div class="section level2">

## Value

The modified `omop_plan` with the concept dictionary output appended.

</div>

<div class="section level2">

## See also

<div class="dont-index">

`ds.omop.plan.options`

</div>

</div>

<div class="section level2">

## Examples

<div class="sourceCode">

``` r
if (FALSE) { # \dontrun{
plan <- ds.omop.plan()
plan <- ds.omop.plan.events(plan, "conditions", "condition_occurrence",
  concept_set = c(201826))
plan <- ds.omop.plan.concept_dictionary(plan)
} # }
```

</div>

</div>

</div>
