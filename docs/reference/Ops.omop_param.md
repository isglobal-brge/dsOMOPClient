<div id="main" class="col-md-9" role="main">

# Arithmetic on numeric parameter placeholders

<div class="ref-description section level2">

`+`, `-`, `*` and `/` (and unary minus) combine an integer or number
`omop_param` with numeric literals or other numeric parameters into a
placeholder expression, evaluated when its parameters are bound. No
other operator applies to a parameter.

</div>

<div class="section level2">

## Usage

<div class="sourceCode">

``` r
# S3 method for class 'omop_param'
Ops(e1, e2)
```

</div>

</div>

<div class="section level2">

## Arguments

-   e1, e2:

    Operands.

</div>

<div class="section level2">

## Value

A parameter expression (class `"omop_param_op"`).

</div>

</div>
