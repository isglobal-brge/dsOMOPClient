<div id="main" class="col-md-9" role="main">

# Build a custom filter tree from a set of variables' row-level filters

<div class="ref-description section level2">

Collects every `"row"`-level `omop_filter` attached to the given
variables (`v$filters`) and compiles them into a single AND/OR tree in
the server's `.compileFilter()` DSL. This is what carries per-variable
row filters (e.g. `value_bin`, `date_range`) from the recipe into the
plan's `output$filters$custom`, where the server validates them
fail-closed and ANDs them into the extraction WHERE.

</div>

<div class="section level2">

## Usage

<div class="sourceCode">

``` r
.variables_custom_filter(vars, table = NULL)
```

</div>

</div>

<div class="section level2">

## Arguments

-   vars:

    List of `omop_variable` objects (typically one table's).

-   table:

    Character or `NULL`; source OMOP table.

</div>

<div class="section level2">

## Value

A filter-tree list, or `NULL` if no row filters are present.

</div>

</div>
