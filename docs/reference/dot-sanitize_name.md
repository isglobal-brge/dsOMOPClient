<div id="main" class="col-md-9" role="main">

# Sanitize a concept name into a valid R variable name

<div class="ref-description section level2">

Converts a human-readable concept name into a safe R variable name by
lowercasing, replacing non-alphanumeric characters with underscores, and
truncating to 50 characters.

</div>

<div class="section level2">

## Usage

<div class="sourceCode">

``` r
.sanitize_name(x)
```

</div>

</div>

<div class="section level2">

## Arguments

-   x:

    Character; the name to sanitize.

</div>

<div class="section level2">

## Value

Character; a valid R variable name.

</div>

</div>
