<div id="main" class="col-md-9" role="main">

# Generate reproducible R code from a recipe

<div class="ref-description section level2">

Produces a minimal R script that, when executed, recreates the recipe
from scratch. The output starts with a declarative `omop_recipe(...)`
expression whose arguments are nested calls to the leaf constructors
(`omop_variable*`, `omop_filter*`, `omop_output`, `omop_population`,
`omop_variable_block`). When block members have been edited, explicit
corrections preserve their names, order, definitions and provenance.
Does not include `library()` calls or header comments.

</div>

<div class="section level2">

## Usage

<div class="sourceCode">

``` r
recipe_to_code(recipe)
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

Character string containing executable R code.

</div>

<div class="section level2">

## See also

<div class="dont-index">

`recipe_export_json`, `omop_recipe`

</div>

</div>

<div class="section level2">

## Examples

<div class="sourceCode">

``` r
if (FALSE) { # \dontrun{
code <- recipe_to_code(recipe)
cat(code)
} # }
```

</div>

</div>

</div>
