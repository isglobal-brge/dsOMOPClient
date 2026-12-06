<div id="main" class="col-md-9" role="main">

# Collapse numeric observations by recorded calendar day

<div class="ref-description section level2">

Collapse numeric observations by recorded calendar day

</div>

<div class="section level2">

## Usage

<div class="sourceCode">

``` r
omop_number_daily(
  input,
  reducer,
  within_day = "mean",
  missing = "skip",
  number_spec = NULL
)
```

</div>

</div>

<div class="section level2">

## Arguments

-   input:

    Numeric event rows or an unreduced same-event numeric expression.

-   reducer:

    Explicit numeric omop_reduce declaration, with value/unit omitted.

-   within_day:

    mean, max or first in canonical event order.

-   missing:

    skip or propagate within each day, independently of the outer
    reducer.

-   number_spec:

    Final numeric presentation after both reductions.

</div>

<div class="section level2">

## Value

An ordinary numeric variable requiring the number.daily capability.

</div>

<div class="section level2">

## Details

Selection precedes grouping by person/consumer episode, source, concept,
normalized coordinate and recorded date. Input presentation precedes
collapse. No absent days are filled. Selected-row ranges and visit
identities are discarded, including for first. Multiple concepts require
an explicitly declared common coordinate; they remain separate
concept-day observations.

</div>

</div>
