<div id="main" class="col-md-9" role="main">

# Validate an instance against a schema (2020-12 subset)

<div class="ref-description section level2">

Validate an instance against a schema (2020-12 subset)

</div>

<div class="section level2">

## Usage

<div class="sourceCode">

``` r
.jsonSchemaValidate(schema, instance, root = schema, path = "")
```

</div>

</div>

<div class="section level2">

## Arguments

-   schema:

    Parsed schema (list) or a boolean schema.

-   instance:

    Parsed instance.

-   root:

    Root schema used to resolve local references.

-   path:

    JSON pointer of the instance being validated (for messages).

</div>

<div class="section level2">

## Value

list(valid = logical(1), errors = character()) where each error is
"\<instance pointer\>: \<message\>".

</div>

</div>
