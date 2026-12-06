<div id="main" class="col-md-9" role="main">

# Apply a JSON Schema's \`default\` keywords to an instance

<div class="ref-description section level2">

Defaults are added in the schema branch the instance matches
(properties, additionalProperties, items, allOf, the first matching
oneOf/anyOf branch, if/then/else), recursively. Nothing else is added.

</div>

<div class="section level2">

## Usage

<div class="sourceCode">

``` r
.pnv2ApplyDefaults(schema, x, root)
```

</div>

</div>

<div class="section level2">

## Arguments

-   schema:

    Parsed schema node.

-   x:

    Instance (as parsed with \`simplifyVector = FALSE\`).

-   root:

    Root schema for \`$ref\` resolution.

</div>

<div class="section level2">

## Value

The instance with every absent defaulted property present.

</div>

</div>
