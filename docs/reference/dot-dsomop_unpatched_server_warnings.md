<div id="main" class="col-md-9" role="main">

# Plain warnings for servers older than dsOMOP 2.11.1

<div class="ref-description section level2">

Such a server lacks the complete dsOMOP 2.11.1 count, model and calendar
disclosure fixes (catalogue, core methods and physical result readers);
a newer client cannot repair a server, and never claims to.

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

Character vector of warnings, one per server older than 2.11.1.

</div>

</div>
