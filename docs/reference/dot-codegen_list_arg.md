<div id="main" class="col-md-9" role="main">

# Wrap constructor-call code strings as a declarative slot argument

<div class="ref-description section level2">

Used by `recipe_to_code` to pass each `omop_recipe()` slot (populations,
blocks, variables, outputs) a single nested expression. A lone element
is emitted bare (e.g. `omop_output(...)`); multiple elements are wrapped
in `list(...)`. Returns a `.codegen_raw()` value so the enclosing
`.codegen_call()` injects it verbatim.

</div>

<div class="section level2">

## Usage

<div class="sourceCode">

``` r
.codegen_list_arg(code_strings)
```

</div>

</div>

<div class="section level2">

## Arguments

-   code_strings:

    Character vector of constructor-call code strings.

</div>

<div class="section level2">

## Value

A `.codegen_raw()` string, or `NULL` when empty.

</div>

</div>
