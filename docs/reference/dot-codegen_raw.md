<div id="main" class="col-md-9" role="main">

# Mark a string as already-generated R code

<div class="ref-description section level2">

Wraps a code string so `.codegen_call()` injects it verbatim instead of
deparsing it (used for nested constructor calls such as filter lists).

</div>

<div class="section level2">

## Usage

<div class="sourceCode">

``` r
.codegen_raw(code)
```

</div>

</div>

<div class="section level2">

## Arguments

-   code:

    Character; R code to inject verbatim.

</div>

<div class="section level2">

## Value

The string with class `"codegen_raw"`.

</div>

</div>
