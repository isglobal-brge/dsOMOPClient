<div id="main" class="col-md-9" role="main">

# Create a variable block

<div class="ref-description section level2">

A variable block groups variables that share a source table, time
window, and row-level filters. When passed to `omop_recipe` via its
`blocks` argument, the block's `concept_ids` are expanded into
individual `omop_variable` objects that inherit the block's defaults.
This is the compact way to add many concepts from one table.

</div>

<div class="section level2">

## Usage

<div class="sourceCode">

``` r
omop_variable_block(
  id = NULL,
  table,
  concept_ids = integer(0),
  concept_names = NULL,
  time_window = NULL,
  format = "raw",
  value_source = NULL,
  suffix_mode = "index",
  filters = list(),
  population_id = "base",
  expand = FALSE,
  reference_date = NULL,
  unit = NULL,
  where = NULL,
  visit = NULL,
  concept_col = NULL,
  visit_filter = NULL
)
```

</div>

</div>

<div class="section level2">

## Arguments

-   id:

    Character or `NULL`; block ID (auto-generated from table and concept
    count if `NULL`).

-   table:

    Character; shared source OMOP CDM table (e.g.
    `"condition_occurrence"`).

-   concept_ids:

    Integer vector; concept IDs for all variables in the block.

-   concept_names:

    Character vector or `NULL`; human-readable names matching
    `concept_ids` positionally.

-   time_window:

    Named list with `start`/`end` offsets, or `NULL` for no window.

-   format:

    Character; default output format for variables in this block (e.g.
    `"binary"`, `"count"`).

-   value_source:

    Character or `NULL`; default value source column (e.g.
    `"value_as_number"`).

-   suffix_mode:

    Character; naming mode for multi-column expansion (`"index"`,
    `"range"`, or `"label"`).

-   filters:

    List of `omop_filter` objects; row-level filters applied to all
    variables in the block.

-   population_id:

    Character; which population this block belongs to (default
    `"base"`).

-   expand:

    Logical; if `TRUE`, expand the block's concepts to include
    vocabulary descendants server-side (default `FALSE`).

-   reference_date:

    Character/Date or `NULL`; fixed reference date required for a
    `"time_since"` block.

-   unit:

    Character or `NULL`; `"day"` (default for `time_since`) or complete
    calendar `"month"` units.

-   where:

    (2.10.3) A row predicate from `omop_where` applied to every variable
    of the block.

-   visit:

    (2.10.3) `NULL`, `list(type = <visit_concept_ids>)` or `"index"`,
    for every variable of the block.

-   concept_col:

    (2.10.3) Concept column the block's concepts scope.

-   visit_filter:

    (2.10.3) Legacy alias of `visit`, spelled as in `omop_variable`:
    `list(concept_ids = <visit_concept_ids>)` is
    `visit = list(type = <visit_concept_ids>)`. Giving both is an error.

</div>

<div class="section level2">

## Value

An `omop_variable_block` object.

</div>

<div class="section level2">

## See also

<div class="dont-index">

`omop_recipe`, `omop_variable`

</div>

</div>

<div class="section level2">

## Examples

<div class="sourceCode">

``` r
if (FALSE) { # \dontrun{
recipe <- omop_recipe(
  blocks = omop_variable_block(
    table = "condition_occurrence",
    concept_ids = c(201820, 320128),
    concept_names = c("Type 2 diabetes", "Essential hypertension"),
    format = "binary"
  ),
  outputs = omop_output(type = "wide")
)
} # }
```

</div>

</div>

</div>
