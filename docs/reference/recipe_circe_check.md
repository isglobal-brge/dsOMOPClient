<div id="main" class="col-md-9" role="main">

# Check a Circe definition without execution

<div class="ref-description section level2">

Reports independent unsupported clauses in structural path order.
Malformed JSON, duplicate keys and exceeded size/depth limits produce a
root refusal. Arbitrary input values and exception payloads are never
included in issues. Import/export use this same checker and never return
a weakened definition.

</div>

<div class="section level2">

## Usage

<div class="sourceCode">

``` r
recipe_circe_check(x, direction = "import")
```

</div>

</div>

<div class="section level2">

## Arguments

-   x:

    A JSON string, file or parsed list for import; a recipe for export.

-   direction:

    Exactly `"import"` or `"export"`.

</div>

<div class="section level2">

## Value

A list with supported, adapter_version, matrix_version and issues.

</div>

</div>
