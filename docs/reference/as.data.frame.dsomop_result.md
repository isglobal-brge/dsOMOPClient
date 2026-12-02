# Convert dsomop\_result to data.frame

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

## Usage

``` r
# S3 method for class 'dsomop_result'
as.data.frame(x, ...)

# S3 method for class 'dsomop_summary'
as.data.frame(x, ...)
```

## Arguments

  - x:
    
    A `dsomop_result` object or its pooled list summary.

  - ...:
    
    Additional arguments (ignored).

## Value

A data frame: the pooled result, the stacked per-server results with a
`server` column for split results, or an empty data frame.

## Examples

``` r
if (FALSE) { # \dontrun{
res <- ds.omop.achilles.results(analysis_ids = 1, type = "both")
df <- as.data.frame(res)
head(df)
} # }
```
