<div id="main" class="col-md-9" role="main">

# Remove a population from the recipe

<div class="ref-description section level2">

Removes a population node from the recipe's population DAG. The base
population cannot be removed.

</div>

<div class="section level2">

## Usage

<div class="sourceCode">

``` r
recipe_remove_population(recipe, id)
```

</div>

</div>

<div class="section level2">

## Arguments

-   recipe:

    An `omop_recipe` object.

-   id:

    Character; population ID to remove (must not be `"base"`).

</div>

<div class="section level2">

## Value

The modified `omop_recipe` object.

</div>

<div class="section level2">

## See also

<div class="dont-index">

`omop_recipe`

</div>

</div>

</div>
