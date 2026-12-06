<div id="main" class="col-md-9" role="main">

# Save a recipe to JSON or YAML

<div class="ref-description section level2">

Convenience wrapper around `recipe_export_json` and
`recipe_export_yaml`. The format is inferred from the file extension
unless supplied explicitly.

</div>

<div class="section level2">

## Usage

<div class="sourceCode">

``` r
recipe_save(recipe, file, format = NULL)
```

</div>

</div>

<div class="section level2">

## Arguments

-   recipe:

    An `omop_recipe` object.

-   file:

    Character; destination path ending in `.json`, `.yml`, or `.yaml`.

-   format:

    Character or `NULL`; optional explicit format: `"json"` or `"yaml"`.

</div>

<div class="section level2">

## Value

The file path invisibly.

</div>

<div class="section level2">

## See also

<div class="dont-index">

`recipe_load`, `recipe_export_json`, `recipe_export_yaml`

</div>

</div>

<div class="section level2">

## Examples

<div class="sourceCode">

``` r
if (FALSE) { # \dontrun{
recipe_save(recipe, "analysis_recipe.yml")
recipe_save(recipe, "analysis_recipe.json")
} # }
```

</div>

</div>

</div>
