<div id="main" class="col-md-9" role="main">

# Export a recipe to JSON

<div class="ref-description section level2">

Serializes the recipe to a JSON string or file. All object classes are
stripped for clean serialization. The JSON format includes a schema
version tag (`"1"`) and can be re-imported with `recipe_import_json`.

</div>

<div class="section level2">

## Usage

<div class="sourceCode">

``` r
recipe_export_json(recipe, file = NULL)
```

</div>

</div>

<div class="section level2">

## Arguments

-   recipe:

    An `omop_recipe` object.

-   file:

    Character or `NULL`; file path to write. If `NULL`, returns the JSON
    string directly.

</div>

<div class="section level2">

## Value

If `file` is `NULL`, returns a JSON string (invisibly). Otherwise writes
to `file` and returns the file path invisibly.

</div>

<div class="section level2">

## See also

<div class="dont-index">

`recipe_import_json`, `recipe_to_code`

</div>

</div>

<div class="section level2">

## Examples

<div class="sourceCode">

``` r
if (FALSE) { # \dontrun{
json <- recipe_export_json(recipe)
recipe_export_json(recipe, file = "my_recipe.json")
} # }
```

</div>

</div>

</div>
