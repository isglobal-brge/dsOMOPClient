<div id="main" class="col-md-9" role="main">

# Import a recipe from JSON

<div class="ref-description section level2">

Reconstructs an `omop_recipe` from a JSON string or file previously
created by `recipe_export_json`. Automatically detects whether the input
is a file path or a raw JSON string. Nested filter groups, blocks,
output options, population filters, variable filters, and metadata are
preserved.

</div>

<div class="section level2">

## Usage

<div class="sourceCode">

``` r
recipe_import_json(json)
```

</div>

</div>

<div class="section level2">

## Arguments

-   json:

    Character; a JSON string, or a file path to a JSON file.

</div>

<div class="section level2">

## Value

An `omop_recipe` object.

</div>

<div class="section level2">

## See also

<div class="dont-index">

`recipe_export_json`

</div>

</div>

<div class="section level2">

## Examples

<div class="sourceCode">

``` r
if (FALSE) { # \dontrun{
recipe <- recipe_import_json("my_recipe.json")
recipe <- recipe_import_json('{"version":"1","populations":{...}}')
} # }
```

</div>

</div>

</div>
