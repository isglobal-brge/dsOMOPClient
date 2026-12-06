<div id="main" class="col-md-9" role="main">

# Add a population to the recipe

<div class="ref-description section level2">

Registers a new population node in the recipe's population DAG. The
population's parent (if any) must already exist in the recipe. The base
population is created automatically by `omop_recipe`.

</div>

<div class="section level2">

## Usage

<div class="sourceCode">

``` r
recipe_add_population(recipe, population)
```

</div>

</div>

<div class="section level2">

## Arguments

-   recipe:

    An `omop_recipe` object.

-   population:

    An `omop_population` object to add.

</div>

<div class="section level2">

## Value

The modified `omop_recipe` object.

</div>

<div class="section level2">

## See also

<div class="dont-index">

`omop_population`, `omop_recipe`

</div>

</div>

</div>
