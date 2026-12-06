<div id="main" class="col-md-9" role="main">

# Add a variable to the recipe

<div class="ref-description section level2">

Adds a single variable to the recipe. Either pass a pre-built
`omop_variable` object, or pass arguments directly which will be
forwarded to `omop_variable()`. The variable name is deduplicated if it
conflicts with existing names.

</div>

<div class="section level2">

## Usage

<div class="sourceCode">

``` r
recipe_add_variable(recipe, variable = NULL, ...)
```

</div>

</div>

<div class="section level2">

## Arguments

-   recipe:

    An `omop_recipe` object.

-   variable:

    An `omop_variable` object, or `NULL` to construct from `...`.

-   ...:

    If `variable` is `NULL`, arguments passed to `omop_variable()`.

</div>

<div class="section level2">

## Value

The modified `omop_recipe` object.

</div>

<div class="section level2">

## See also

<div class="dont-index">

`omop_variable`, `omop_recipe`

</div>

</div>

</div>
