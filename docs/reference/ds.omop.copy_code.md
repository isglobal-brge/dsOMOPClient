<div id="main" class="col-md-9" role="main">

# Copy reproducible R code to clipboard

<div class="ref-description section level2">

Extracts the stored R code from a `dsomop_result` object and copies it
to the system clipboard using the clipr package. If clipr is not
installed or clipboard access fails, the code is printed to the console
instead.

</div>

<div class="section level2">

## Usage

<div class="sourceCode">

``` r
ds.omop.copy_code(x)
```

</div>

</div>

<div class="section level2">

## Arguments

-   x:

    A `dsomop_result` object.

</div>

<div class="section level2">

## Value

Invisibly returns the code string (character).

</div>

<div class="section level2">

## Examples

<div class="sourceCode">

``` r
if (FALSE) { # \dontrun{
res <- ds.omop.achilles.results(analysis_ids = 1)
ds.omop.copy_code(res)  # copies to clipboard
} # }
```

</div>

</div>

</div>
