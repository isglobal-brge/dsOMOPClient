<div id="main" class="col-md-9" role="main">

# Load a recipe from JSON or YAML

<div class="ref-description section level2">

Convenience wrapper around `recipe_import_json` and
`recipe_import_yaml`. The parser is selected from the file extension.

</div>

<div class="section level2">

## Usage

<div class="sourceCode">

``` r
recipe_load(file)
```

</div>

</div>

<div class="section level2">

## Arguments

-   file:

    Character; source path ending in `.json`, `.yml`, or `.yaml`.

</div>

<div class="section level2">

## Value

An `omop_recipe` object.

</div>

<div class="section level2">

## See also

<div class="dont-index">

`recipe_save`, `recipe_import_json`, `recipe_import_yaml`

</div>

</div>

<div class="section level2">

## Examples

<div class="sourceCode">

``` r
if (FALSE) { # \dontrun{
recipe <- recipe_load("analysis_recipe.yml")
} # }
```

</div>

</div>

</div>
