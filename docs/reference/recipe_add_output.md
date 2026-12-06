<div id="main" class="col-md-9" role="main">

# Add an output specification to the recipe

<div class="ref-description section level2">

Registers an output specification that defines how extracted data should
be shaped. Multiple outputs can target different subsets of variables
and populations, each producing a separate server-side dataset.

</div>

<div class="section level2">

## Usage

<div class="sourceCode">

``` r
recipe_add_output(recipe, output)
```

</div>

</div>

<div class="section level2">

## Arguments

-   recipe:

    An `omop_recipe` object.

-   output:

    An `omop_output` object.

</div>

<div class="section level2">

## Value

The modified `omop_recipe` object.

</div>

<div class="section level2">

## See also

<div class="dont-index">

`omop_output`, `omop_recipe`

</div>

</div>

</div>
