<div id="main" class="col-md-9" role="main">

# Ensure a variable name is unique within existing names

<div class="ref-description section level2">

Appends numeric suffixes (`_2`, `_3`, etc.) to resolve collisions with
existing names. Also escapes R reserved words by appending `_var`.

</div>

<div class="section level2">

## Usage

<div class="sourceCode">

``` r
.ensure_unique_name(name, existing)
```

</div>

</div>

<div class="section level2">

## Arguments

-   name:

    Character; proposed name.

-   existing:

    Character vector; existing names to check against.

</div>

<div class="section level2">

## Value

Character; a unique name (with `_2`, `_3` suffixes if needed).

</div>

</div>
