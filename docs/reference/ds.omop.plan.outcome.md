<div id="main" class="col-md-9" role="main">

# Add an outcome extraction (convenience wrapper)

<div class="ref-description section level2">

Convenience function that wraps `ds.omop.plan.events` with
`representation = list(format = "features")` to produce a person-level
binary outcome indicator for the given concept set. This is a shorthand
for defining an event-level features output focused on outcome
identification.

</div>

<div class="section level2">

## Usage

<div class="sourceCode">

``` r
ds.omop.plan.outcome(plan, name, concept_set, table = "condition_occurrence")
```

</div>

</div>

<div class="section level2">

## Arguments

-   plan:

    An `omop_plan` object.

-   name:

    Character; output name used as a key in the plan's outputs list.

-   concept_set:

    Numeric vector; concept IDs that define the outcome event.

-   table:

    Character; source OMOP table containing the outcome events.

</div>

<div class="section level2">

## Value

The modified `omop_plan` with the outcome output appended.

</div>

<div class="section level2">

## See also

<div class="dont-index">

`ds.omop.plan.events`, `ds.omop.plan.survival`

</div>

</div>

<div class="section level2">

## Examples

<div class="sourceCode">

``` r
if (FALSE) { # \dontrun{
plan <- ds.omop.plan()
plan <- ds.omop.plan.outcome(plan,
  name = "diabetes_outcome",
  concept_set = c(201826),
  table = "condition_occurrence"
)
} # }
```

</div>

</div>

</div>
