# Union and de-duplicate per-site vocabulary data frames

Vocabulary/CDM metadata is reference data: a given concept, vocabulary,
domain, or concept class exists independently on each server, so the
cross- site view is simply their set union (not a sum). This helper
row-binds the per-site data frames (retaining every column and filling
absent fields with typed `NA`) and drops duplicate rows. Empty frames
retain their schema. A partial or malformed server response returns
`NULL` rather than claiming an incomplete union is federation-wide.
Returns `NULL` when there is nothing to pool.

## Usage

``` r
.pool_vocab_union(per_site)
```

## Arguments

  - per\_site:
    
    Named list of per-server data frames.

## Value

A single de-duplicated data frame, or `NULL`.
