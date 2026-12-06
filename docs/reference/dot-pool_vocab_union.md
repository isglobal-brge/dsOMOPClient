<div id="main" class="col-md-9" role="main">

# Union and de-duplicate per-site vocabulary data frames

<div class="ref-description section level2">

Vocabulary/CDM metadata is reference data: a given concept, vocabulary,
domain, or concept class exists independently on each server, so the
cross- site view is simply their set union (not a sum). This helper
row-binds the per-site data frames (retaining every column and filling
absent fields with typed `NA`) and drops duplicate rows. Empty frames
retain their schema. A partial or malformed server response returns
`NULL` rather than claiming an incomplete union is federation-wide.
Returns `NULL` when there is nothing to pool.

</div>

<div class="section level2">

## Usage

<div class="sourceCode">

``` r
.pool_vocab_union(per_site)
```

</div>

</div>

<div class="section level2">

## Arguments

-   per_site:

    Named list of per-server data frames.

</div>

<div class="section level2">

## Value

A single de-duplicated data frame, or `NULL`.

</div>

</div>
