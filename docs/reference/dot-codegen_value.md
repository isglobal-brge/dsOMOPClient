<div id="main" class="col-md-9" role="main">

# Format an R value for recipe code generation

<div class="ref-description section level2">

Deparse-based replacement for `.format_r_value()`: `deparse()` escapes
quotes/backslashes in strings correctly, keeps the `L` suffix on
integers, and emits valid literals for (nested) named lists.

</div>

<div class="section level2">

## Usage

<div class="sourceCode">

``` r
.codegen_value(x)
```

</div>

</div>

<div class="section level2">

## Arguments

-   x:

    An R value, or a string wrapped with `.codegen_raw()`.

</div>

<div class="section level2">

## Value

Character string of valid R code.

</div>

</div>
