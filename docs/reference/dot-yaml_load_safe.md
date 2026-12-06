<div id="main" class="col-md-9" role="main">

# Parse YAML without evaluating embedded R expressions

<div class="ref-description section level2">

The yaml package can be configured globally to evaluate \`!expr\` tags.
The client never accepts executable YAML, irrespective of that
process-wide option. A sentinel handler lets us reject such tags
explicitly while still relying on yaml's parser (instead of attempting
to recognise tags with a regular expression).

</div>

<div class="section level2">

## Usage

<div class="sourceCode">

``` r
.yaml_load_safe(text, sequences_as_lists = FALSE)
```

</div>

</div>

<div class="section level2">

## Arguments

-   text:

    A length-one YAML document.

</div>

<div class="section level2">

## Value

The parsed R object.

</div>

</div>
