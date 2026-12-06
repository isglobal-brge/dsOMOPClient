<div id="main" class="col-md-9" role="main">

# Merge per-server concept levels into one shared ordered spec

<div class="ref-description section level2">

Pure reduction at the heart of the coordination layer: given each
server's `omopFactorLevelsDS` report, it computes, per concept-id
column, the union of admitted levels in one deterministic order. A
column flagged unsafe on any server refuses publication. Shared
assignment has no level-count cap; discovery was already checked at each
site. Numeric-looking IDs sort numerically; other labels use a
locale-independent radix sort.

</div>

<div class="section level2">

## Usage

<div class="sourceCode">

``` r
.unionConceptLevels(per_server)
```

</div>

</div>

<div class="section level2">

## Arguments

-   per_server:

    List of per-server results, each a list with `levels` (named list of
    column -\> character levels), `unsafe` (character vector of
    disclosive columns), and `nfilter_levels_max` (numeric server cap).
    `NULL` entries are rejected because a federation cannot be
    harmonized from partial results.

</div>

<div class="section level2">

## Value

A named list mapping each harmonizable column to its shared, ordered
character levels. Empty list when nothing is harmonizable.

</div>

<div class="section level2">

## Details

Kept side-effect-free (no DSI calls) so the union semantics are unit
testable in isolation.

</div>

</div>
