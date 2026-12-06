<div id="main" class="col-md-9" role="main">

# Add cardinality-safe person-level tables to the plan

<div class="ref-description section level2">

Merges one-row-per-person sources by `person_id`. Raw columns are
accepted only from tables whose cardinality is guaranteed to be at most
one row per person; repeatable clinical tables must be reduced through
explicit feature specifications. For cohort-aware demographics and age
at index, use `ds.omop.plan.baseline` instead.

</div>

<div class="section level2">

## Usage

<div class="sourceCode">

``` r
ds.omop.plan.person_level(plan, tables, name = "person_data")
```

</div>

</div>

<div class="section level2">

## Arguments

-   plan:

    An `omop_plan` object.

-   tables:

    Named list; each element maps a table name to a character vector of
    column names to include, e.g.
    `list(person = c("gender_concept_id", "race_concept_id"))`. Each
    column vector may be *named* to rename columns in the output:
    `c(sex = "gender_concept_id", race = "race_concept_id")` yields
    output columns `sex` and `race`. Unnamed entries keep their source
    name. Identifier columns cannot be renamed (they are stripped
    server-side regardless).

-   name:

    Character; output name used as a key in the plan's outputs list and
    as the default symbol name on the server.

</div>

<div class="section level2">

## Value

The modified `omop_plan` with the person-level output appended.

</div>

<div class="section level2">

## See also

<div class="dont-index">

`ds.omop.plan.baseline`, `ds.omop.plan.events`

</div>

</div>

<div class="section level2">

## Examples

<div class="sourceCode">

``` r
if (FALSE) { # \dontrun{
plan <- ds.omop.plan()
plan <- ds.omop.plan.person_level(plan,
  tables = list(
    person = c("gender_concept_id", "race_concept_id")
  ),
  name = "demographics"
)

# Rename columns at request time with a named vector
plan <- ds.omop.plan.person_level(plan,
  tables = list(person = c(sex = "gender_concept_id",
                           race = "race_concept_id")),
  name = "demographics"
)
} # }
```

</div>

</div>

</div>
