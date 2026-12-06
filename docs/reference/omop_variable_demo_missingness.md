<div id="main" class="col-md-9" role="main">

# Create a demographics missingness variable

<div class="ref-description section level2">

Produces a derived variable counting the number of missing or
zero-valued demographic fields per person (0-6 range).

</div>

<div class="section level2">

## Usage

<div class="sourceCode">

``` r
omop_variable_demo_missingness(name = "demo_missingness")
```

</div>

</div>

<div class="section level2">

## Arguments

-   name:

    Character; output column name (default `"demo_missingness"`).

</div>

<div class="section level2">

## Value

An `omop_variable` with `format = "demo_missingness"`.

</div>

</div>
