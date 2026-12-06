<div id="main" class="col-md-9" role="main">

# Export a recipe population to an OHDSI Circe cohort expression

<div class="ref-description section level2">

Exports a population using the Circe cohort-expression JSON format used
by ATLAS. Imported definitions execute through typed language-2
operators and retain their source JSON and provenance. An unchanged
import exports its complete original expression; edits to supported
operators are translated back to Circe. Unsupported edits raise an
error.

</div>

<div class="section level2">

## Usage

<div class="sourceCode">

``` r
recipe_export_circe(recipe, population_id = "base", file = NULL)
```

</div>

</div>

<div class="section level2">

## Arguments

-   recipe:

    An `omop_recipe` object.

-   population_id:

    Character; which population to export (default `"base"`).

-   file:

    Character or `NULL`; path to write the Circe JSON to. If `NULL`, the
    JSON string is returned.

</div>

<div class="section level2">

## Value

The Circe JSON string (if `file` is `NULL`) or the file path invisibly.

</div>

<div class="section level2">

## Details

The bridge covers 16 CDM event types, mixed concept expansion and
exclusion flags, multiple entry events, First/Last/All selection at each
stage, nested ALL/ANY/AT_LEAST/AT_MOST groups, inclusion rules,
demographics, observation requirements, independent start/end windows,
occurrence counts, DateOffset ends, censoring, date adjustments and ERA
collapse. Protected typed event attributes include numeric/date ranges
and standard concept selectors.

Source values and source concept selectors, provider/location linkage,
event-level correlated criteria, CustomEra and LocationRegion are
refused with a construct-specific explanation. Custom drug ends require
a blocked source-concept selector. Arbitrary native recipe estimands
(including person-set operations and coverage-policy overrides) have no
exact export. Use `recipe_circe_check` for field-level diagnostics and
`recipe_circe_support` for the coverage matrix.

The original legacy export subset remains available for populations
built with `omop_index_event`. Its recurrent episodes lack Circe's
collapse rule, so legacy All export remains refused. Imported
expressions require a server advertising `population.circe`; they cannot
be downgraded to language 1 without losing semantics. The variable and
output layers are outside the Circe cohort expression.

</div>

<div class="section level2">

## See also

<div class="dont-index">

`recipe_import_circe`, `omop_population`

</div>

</div>

<div class="section level2">

## Examples

<div class="sourceCode">

``` r
if (FALSE) { # \dontrun{
recipe <- omop_recipe(
  populations = omop_population(
    id = "t2d", label = "Type 2 diabetes, female, 18-65",
    index_event = omop_index_event(201820, "condition_occurrence"),
    filters = list(
      omop_filter_sex("F"),
      omop_filter_age(18, 65))),
  outputs = omop_output(type = "wide", population_id = "t2d"))
circe_json <- recipe_export_circe(recipe, population_id = "t2d")
# Imports the executable supported subset:
pop <- recipe_import_circe(circe_json)
} # }
```

</div>

</div>

</div>
