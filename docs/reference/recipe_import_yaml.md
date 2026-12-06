<div id="main" class="col-md-9" role="main">

# Import a recipe from YAML

<div class="ref-description section level2">

Reconstructs an `omop_recipe` from a YAML string or file previously
created by `recipe_export_yaml`.

</div>

<div class="section level2">

## Usage

<div class="sourceCode">

``` r
recipe_import_yaml(yaml)
```

</div>

</div>

<div class="section level2">

## Arguments

-   yaml:

    Character; a YAML string, or a file path to a YAML file.

</div>

<div class="section level2">

## Value

An `omop_recipe` object.

</div>

<div class="section level2">

## See also

<div class="dont-index">

`recipe_export_yaml`, `recipe_import_json`

</div>

</div>

<div class="section level2">

## Examples

<div class="sourceCode">

``` r
if (FALSE) { # \dontrun{
recipe <- recipe_import_yaml("my_recipe.yml")
} # }
```

</div>

</div>

</div>
