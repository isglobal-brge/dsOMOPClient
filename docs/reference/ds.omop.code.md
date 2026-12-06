<div id="main" class="col-md-9" role="main">

# Get the R code that produced a result

<div class="ref-description section level2">

Extracts the stored R code string from a `dsomop_result` object, which
can be used to reproduce the analysis. The code is captured
automatically when each client wrapper function is called.

</div>

<div class="section level2">

## Usage

<div class="sourceCode">

``` r
ds.omop.code(x)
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

Character string containing the reproducible R code. Returns an empty
string if no code was captured.

</div>

<div class="section level2">

## Examples

<div class="sourceCode">

``` r
if (FALSE) { # \dontrun{
res <- ds.omop.achilles.results(analysis_ids = 1)
ds.omop.code(res)
} # }
```

</div>

</div>

</div>
