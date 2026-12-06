<div id="main" class="col-md-9" role="main">

# Subset an already-gated result's frames to requested concept id(s)

<div class="ref-description section level2">

Post-gate, cosmetic row selection: keeps only the rows whose
covariate/concept id is in `concept_id`, in BOTH the pooled and per-site
frames. This is a plain subset of numbers that already cleared the
server's disclosure gate — it is NOT a new gate and never recovers a
suppressed cell. Frames without an id column are returned untouched
(defensive).

</div>

<div class="section level2">

## Usage

<div class="sourceCode">

``` r
.analysis_filter_concepts(result, concept_id = NULL)
```

</div>

</div>

<div class="section level2">

## Arguments

-   result:

    A `dsomop_result`.

-   concept_id:

    Integer vector of concept ids to keep, or `NULL`.

</div>

<div class="section level2">

## Value

The `dsomop_result` with its frames row-subset.

</div>

</div>
