<div id="main" class="col-md-9" role="main">

# Create a dsomop_result object

<div class="ref-description section level2">

Constructs a standardised `dsomop_result` S3 object that wraps every
dsOMOPClient function return value. The object stores per-site results,
an optional pooled (cross-server aggregated) result, and metadata
including the reproducible R code that produced the result, the
timestamp, and any pooling warnings.

</div>

<div class="section level2">

## Usage

<div class="sourceCode">

``` r
dsomop_result(per_site, pooled = NULL, meta = list(), schema = per_site)
```

</div>

</div>

<div class="section level2">

## Arguments

-   per_site:

    Named list mapping server names to their raw results (data frames,
    lists, or scalars).

-   pooled:

    `NULL` (default) or a single aggregated result (typically a data
    frame) combining all servers.

-   meta:

    Named list of metadata. Recognised elements: `call_code` (character;
    reproducible R code), `scope` (character; `"per_site"` or
    `"pooled"`), `type` (character; `"split"`, `"combine"`, or
    `"both"`), `pooling_policy` (character; `"strict"` or
    `"pooled_only_ok"`), `warnings` (character vector of pooling
    warnings). Further elements, such as `pooling` (method and estimand
    of the pooled result) and `pooling_reason` (why no pooled result was
    formed), are kept as given.

-   schema:

    Per-site prototypes for the pooled output, defaulting to `per_site`.
    Use an empty list for a derived display whose schema differs from
    the server wire payload (for example a statistical release).

</div>

<div class="section level2">

## Value

A `dsomop_result` object (a list with class
`c("dsomop_result", "list")`). A present pooled result has no NULL
leaves. Fields without a released value or a pooling rule are typed
`NA`, with a warning; non-additive fields are never implicitly summed.
List summaries support direct `as.data.frame()` conversion.

</div>

</div>
