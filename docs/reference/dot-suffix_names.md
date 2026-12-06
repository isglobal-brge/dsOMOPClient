<div id="main" class="col-md-9" role="main">

# Generate suffixed names for multi-column variables

<div class="ref-description section level2">

Produces a vector of column names from a base name by appending index,
range, or label suffixes. Used when a single variable expands into
multiple output columns.

</div>

<div class="section level2">

## Usage

<div class="sourceCode">

``` r
.suffix_names(
  base_name,
  n,
  mode = c("index", "range", "label"),
  labels = NULL,
  ranges = NULL
)
```

</div>

</div>

<div class="section level2">

## Arguments

-   base_name:

    Character; base variable name.

-   n:

    Integer; number of columns to generate.

-   mode:

    Character; suffix mode ("index", "range", or "label").

-   labels:

    Character vector; labels for "label" mode (optional).

-   ranges:

    Numeric matrix; start/end for "range" mode (optional).

</div>

<div class="section level2">

## Value

Character vector of suffixed names.

</div>

</div>
