<div id="main" class="col-md-9" role="main">

# Convert dsomop_result to data.frame

<div class="ref-description section level2">

Extracts one data frame from a `dsomop_result` object. A split result
(`type = "split"`) stacks the per-server data frames into one frame with
a leading `server` column, so no site is dropped silently. A `"combine"`
or `"both"` result converts its pooled value; scalar summaries become
one row and nested components become list columns. Matrices become
frames and named vectors become one-row summaries. Split results use the
same conversion for each site before stacking the rows. When no pooled
value could be formed, it returns an empty `data.frame()` so a failed
strict federation never degrades to a partial view (use `type = "split"`
or `$per_site` for the per-server results).

</div>

<div class="section level2">

## Usage

<div class="sourceCode">

``` r
# S3 method for class 'dsomop_result'
as.data.frame(x, ...)

# S3 method for class 'dsomop_summary'
as.data.frame(x, ...)
```

</div>

</div>

<div class="section level2">

## Arguments

-   x:

    A `dsomop_result` object or its pooled list summary.

-   ...:

    Additional arguments (ignored).

</div>

<div class="section level2">

## Value

A data frame: the pooled result, the stacked per-server results with a
`server` column for split results, or an empty data frame.

</div>

<div class="section level2">

## Examples

<div class="sourceCode">

``` r
if (FALSE) { # \dontrun{
res <- ds.omop.achilles.results(analysis_ids = 1, type = "both")
df <- as.data.frame(res)
head(df)
} # }
```

</div>

</div>

</div>
