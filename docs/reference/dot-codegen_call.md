<div id="main" class="col-md-9" role="main">

# Build an R call string with deparse-based argument formatting

<div class="ref-description section level2">

Like `.build_code()` but escapes strings safely via `.codegen_value()`
and supports verbatim arguments created with `.codegen_raw()`. `NULL`
arguments are dropped.

</div>

<div class="section level2">

## Usage

<div class="sourceCode">

``` r
.codegen_call(fn_name, ...)
```

</div>

</div>

<div class="section level2">

## Arguments

-   fn_name:

    Character; fully qualified function name.

-   ...:

    Named arguments to include in the call.

</div>

<div class="section level2">

## Value

Character string of the R call.

</div>

</div>
