<div id="main" class="col-md-9" role="main">

# Per-server reasons for a failed DataSHIELD step

<div class="ref-description section level2">

The servers' own messages, as reported to DSI's error callback or kept
by `DSI::datashield.errors()`, instead of DSI's generic "There are some
DataSHIELD errors" notice; each followed by what to do when that is
known.

</div>

<div class="section level2">

## Usage

<div class="sourceCode">

``` r
.ds_failure_detail(errors = list(), condition = NULL, servers = character(0))
```

</div>

</div>

<div class="section level2">

## Arguments

-   errors:

    Named list or character vector of messages per server.

-   condition:

    Optional condition raised by DSI.

-   servers:

    Servers that did not succeed.

</div>

<div class="section level2">

## Value

Character; one line per server.

</div>

</div>
