<div id="main" class="col-md-9" role="main">

# Lint a schema: every branch may use only the supported keywords

<div class="ref-description section level2">

Lint a schema: every branch may use only the supported keywords

</div>

<div class="section level2">

## Usage

<div class="sourceCode">

``` r
.jsonSchemaLint(schema, path = "#")
```

</div>

</div>

<div class="section level2">

## Arguments

-   schema:

    Parsed schema.

-   path:

    Pointer used in messages.

</div>

<div class="section level2">

## Value

Invisibly TRUE; stops on the first unsupported keyword.

</div>

</div>
