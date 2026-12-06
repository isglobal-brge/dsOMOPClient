<div id="main" class="col-md-9" role="main">

# Map a legacy query id to its analysis-catalog entry name

<div class="ref-description section level2">

QueryLibrary templates are registered in the unified catalog under the
pack-prefixed name `"dsomop:<query_id>"`. This prefixes a bare legacy
`query_id` (and leaves an already-prefixed name untouched).

</div>

<div class="section level2">

## Usage

<div class="sourceCode">

``` r
.query_id_to_name(query_id)
```

</div>

</div>

<div class="section level2">

## Arguments

-   query_id:

    Character; a legacy query id or an already-prefixed name.

</div>

<div class="section level2">

## Value

Character; the catalog entry name.

</div>

</div>
