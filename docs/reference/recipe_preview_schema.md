<div id="main" class="col-md-9" role="main">

# Preview the output schema for a recipe

<div class="ref-description section level2">

Returns the projected columns, join keys, source tables, and output
shape for each output defined in the recipe, without executing anything
on the server. Useful for verifying the recipe structure before running
it.

</div>

<div class="section level2">

## Usage

<div class="sourceCode">

``` r
recipe_preview_schema(recipe)
```

</div>

</div>

<div class="section level2">

## Arguments

-   recipe:

    An `omop_recipe` object.

</div>

<div class="section level2">

## Value

A named list of `data.frame`s (one per output), each with columns
`output`, `column`, `source`, `concept`, `type`, and `format`.
Attributes `"join_key"`, `"tables"`, `"output_type"`, and
`"population_id"` are attached to each data.frame.

</div>

<div class="section level2">

## See also

<div class="dont-index">

`recipe_to_plan`, `recipe_preview_stats`

</div>

</div>

<div class="section level2">

## Examples

<div class="sourceCode">

``` r
if (FALSE) { # \dontrun{
schemas <- recipe_preview_schema(recipe)
print(schemas[["output_1"]])
} # }
```

</div>

</div>

</div>
