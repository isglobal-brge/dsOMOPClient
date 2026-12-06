<div id="main" class="col-md-9" role="main">

# Plain warnings for servers older than dsOMOP 2.10.3

<div class="ref-description section level2">

Such a server lacks the dsOMOP 2.10.3 security fixes of its OHDSI
community tools (analysis catalogue, Achilles and OHDSI readers,
statistical releases); a newer client cannot repair a server, and never
claims to.

</div>

<div class="section level2">

## Usage

<div class="sourceCode">

``` r
.dsomop_unpatched_server_warnings(versions)
```

</div>

</div>

<div class="section level2">

## Arguments

-   versions:

    Named character vector of server dsOMOP versions (NA when unknown).

</div>

<div class="section level2">

## Value

Character vector of warnings, one per server older than 2.10.3.

</div>

</div>
