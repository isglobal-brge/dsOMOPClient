<div id="main" class="col-md-9" role="main">

# Add a filter to the recipe

<div class="ref-description section level2">

Registers a filter or filter group in the recipe. Filters are applied
during plan compilation: population-level filters restrict the cohort,
row-level filters restrict events. The filter ID is auto-generated from
the type if not provided.

</div>

<div class="section level2">

## Usage

<div class="sourceCode">

``` r
recipe_add_filter(recipe, filter, id = NULL)
```

</div>

</div>

<div class="section level2">

## Arguments

-   recipe:

    An `omop_recipe` object.

-   filter:

    An `omop_filter` or `omop_filter_group` object.

-   id:

    Character or `NULL`; filter ID (auto-generated from type and
    sequence number if `NULL`).

</div>

<div class="section level2">

## Value

The modified `omop_recipe` object.

</div>

<div class="section level2">

## See also

<div class="dont-index">

`omop_filter`, `omop_recipe`

</div>

</div>

</div>
