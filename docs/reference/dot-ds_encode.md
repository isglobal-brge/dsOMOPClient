<div id="main" class="col-md-9" role="main">

# Encode a complex R object as JSON for DataSHIELD transport

<div class="ref-description section level2">

When passing complex R objects (lists, named vectors) through
datashield.assign.expr() or datashield.aggregate(), Opal serializes them
via deparse(), which generates structure()/c() calls not in the
DataSHIELD whitelist. This helper wraps them as JSON strings. The
server-side .ds_arg() transparently deserializes them. In DSLite, call()
handles native R objects directly, so this function encodes lists,
vectors and named scalars; unnamed scalars pass through.

</div>

<div class="section level2">

## Usage

<div class="sourceCode">

``` r
.ds_encode(x)
```

</div>

</div>

<div class="section level2">

## Arguments

-   x:

    An R object to encode.

</div>

<div class="section level2">

## Value

A base64 JSON string for complex or named input; unnamed scalars
unchanged.

</div>

</div>
