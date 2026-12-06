<div id="main" class="col-md-9" role="main">

# Access dsomop_result elements with backward compatibility

<div class="ref-description section level2">

Custom `$` operator for `dsomop_result` objects. Top-level fields
(`per_site`, `pooled`, `meta`) are returned directly. Any other name
falls through to the `per_site` list, allowing backward-compatible
access patterns such as `result$server_a` instead of
`result$per_site$server_a`.

</div>

<div class="section level2">

## Usage

<div class="sourceCode">

``` r
# S3 method for class 'dsomop_result'
x$name

# S3 method for class 'dsomop_result'
x[[i, exact = TRUE]]

# S3 method for class 'dsomop_listing'
x$name

# S3 method for class 'dsomop_listing'
x[[i, exact = TRUE]]
```

</div>

</div>

<div class="section level2">

## Arguments

-   x:

    A `dsomop_result` object.

-   name:

    Character; the element name to access.

-   i:

    Element name or position, as for `[[`.

-   exact:

    Passed to `[[`.

</div>

<div class="section level2">

## Value

The requested element: a top-level field, or the matching entry from
`per_site`, or `NULL` if not found.

</div>

<div class="section level2">

## Examples

<div class="sourceCode">

``` r
if (FALSE) { # \dontrun{
res <- ds.omop.achilles.status()
res$per_site          # top-level access
res$server_a          # falls through to per_site[["server_a"]]
} # }
```

</div>

</div>

</div>
