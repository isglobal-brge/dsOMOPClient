<div id="main" class="col-md-9" role="main">

# Encode a v2 plan for DataSHIELD transport without losing precision

<div class="ref-description section level2">

Like `.ds_encode()` (URL-safe base64 JSON) but using the canonical
encoder's round-tripping numbers while preserving declaration order,
explicit JSON nulls and empty objects, so the server parses exactly the
plan whose semantic digest the client computed (unit conversion factors
such as 0.45359237 must not be rounded).

</div>

<div class="section level2">

## Usage

<div class="sourceCode">

``` r
.ds_encode_lossless(x)
```

</div>

</div>

</div>
