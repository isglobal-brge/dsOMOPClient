<div id="main" class="col-md-9" role="main">

# Export a recipe to YAML

<div class="ref-description section level2">

Serializes the same portable recipe representation as
`recipe_export_json` to a YAML string or file.

</div>

<div class="section level2">

## Usage

<div class="sourceCode">

``` r
recipe_export_yaml(recipe, file = NULL)
```

</div>

</div>

<div class="section level2">

## Arguments

-   recipe:

    An `omop_recipe` object.

-   file:

    Character or `NULL`; file path to write. If `NULL`, returns the YAML
    string directly.

</div>

<div class="section level2">

## Value

If `file` is `NULL`, returns a YAML string. Otherwise writes to `file`
and returns the file path invisibly.

</div>

<div class="section level2">

## See also

<div class="dont-index">

`recipe_import_yaml`, `recipe_export_json`

</div>

</div>

<div class="section level2">

## Examples

<div class="sourceCode">

``` r
if (FALSE) { # \dontrun{
yaml <- recipe_export_yaml(recipe)
recipe_export_yaml(recipe, file = "my_recipe.yml")
} # }
```

</div>

</div>

</div>
