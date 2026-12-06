<div id="main" class="col-md-9" role="main">

# Resolve a plan file's serialization format

<div class="ref-description section level2">

Picks `"json"` or `"yaml"` from an explicit `format` or the file
extension (`.json` / `.yml` / `.yaml`). Mirrors `.recipe_file_format`.

</div>

<div class="section level2">

## Usage

<div class="sourceCode">

``` r
.plan_file_format(file, format = NULL)
```

</div>

</div>

<div class="section level2">

## Arguments

-   file:

    Character; the file path.

-   format:

    Character or `NULL`; an explicit format override.

</div>

<div class="section level2">

## Value

`"json"` or `"yaml"`.

</div>

</div>
