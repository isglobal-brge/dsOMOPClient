<div id="main" class="col-md-9" role="main">

# Build a concept_set argument, expanding descendants when requested

<div class="ref-description section level2">

Returns a bare integer vector by default, or a concept-set spec of the
form `list(concepts = ids, include_descendants = TRUE)` when any
contributing variable carries `$expand = TRUE`. The server expands the
spec via `.vocabExpandConceptSet` at execution time.

</div>

<div class="section level2">

## Usage

<div class="sourceCode">

``` r
.concept_set_arg(vs, ids)
```

</div>

</div>

<div class="section level2">

## Arguments

-   vs:

    List of `omop_variable` objects contributing the concepts.

-   ids:

    Integer vector of concept IDs.

</div>

<div class="section level2">

## Value

Either an integer vector, a concept-set spec list, or `NULL`.

</div>

</div>
