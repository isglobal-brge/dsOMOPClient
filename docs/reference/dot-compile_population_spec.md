<div id="main" class="col-md-9" role="main">

# Serialize one population for the server's multi-population plan

<div class="ref-description section level2">

Each `omop_population` compiles to a transport-safe spec the server
materializes and gates independently. A set-op population carries its
`list(op, members)` verbatim (the server folds the named members with
the matching cohort algebra). A criteria population compiles its
person-level filter chain to the SAME nested AND/OR `filter_tree` the
base cohort uses (via `.compile_population_filter_tree`), so the server
reuses its existing `.buildCohortFromFilters` path, and carries any
`cohort_definition_id` and `episode_policy`.
`filter_tree`/`cohort_definition_id`/`episode_policy` are included only
when set so a bare population stays compact.

</div>

<div class="section level2">

## Usage

<div class="sourceCode">

``` r
.compile_population_spec(pop)
```

</div>

</div>

<div class="section level2">

## Arguments

-   pop:

    An `omop_population` object.

</div>

<div class="section level2">

## Value

A named list spec with `id`, `label`, `kind` (`"setop"` or
`"criteria"`), and the kind-specific fields.

</div>

</div>
