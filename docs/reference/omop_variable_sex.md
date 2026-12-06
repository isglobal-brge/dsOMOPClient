<div id="main" class="col-md-9" role="main">

# Create a sex (M/F) variable

<div class="ref-description section level2">

Produces a derived variable that maps `gender_concept_id` to `"M"`
(8507) or `"F"` (8532).

</div>

<div class="section level2">

## Usage

<div class="sourceCode">

``` r
omop_variable_sex(name = "sex")
```

</div>

</div>

<div class="section level2">

## Arguments

-   name:

    Character; output column name (default `"sex"`).

</div>

<div class="section level2">

## Value

An `omop_variable` object with `format = "sex_mf"` and a `$derived`
metadata field.

</div>

<div class="section level2">

## See also

<div class="dont-index">

`omop_variable`, `omop_variable_age`

</div>

</div>

<div class="section level2">

## Examples

<div class="sourceCode">

``` r
if (FALSE) { # \dontrun{
recipe <- omop_recipe(variables = omop_variable_sex(),
                      outputs = omop_output(type = "wide"))
} # }
```

</div>

</div>

</div>
