<div id="main" class="col-md-9" role="main">

# Quote a list element name for code generation when needed

<div class="ref-description section level2">

Returns the name unchanged if it is a syntactic R name, otherwise
deparses it as a symbol, escaping backticks and backslashes (filter IDs
such as `"f1_sex"` are syntactic; defensive for arbitrary IDs).

</div>

<div class="section level2">

## Usage

<div class="sourceCode">

``` r
.codegen_name(nm)
```

</div>

</div>

<div class="section level2">

## Arguments

-   nm:

    Character; the element name.

</div>

<div class="section level2">

## Value

Character; a safe name token.

</div>

</div>
