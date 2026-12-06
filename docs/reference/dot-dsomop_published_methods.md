<div id="main" class="col-md-9" role="main">

# The dsOMOP methods each server's profile publishes

<div class="ref-description section level2">

The dsOMOP methods each server's profile publishes

</div>

<div class="section level2">

## Usage

<div class="sourceCode">

``` r
.dsomop_published_methods(conns)
```

</div>

</div>

<div class="section level2">

## Arguments

-   conns:

    DSI connections.

</div>

<div class="section level2">

## Value

Named list per server: `version` (versions recorded with the published
dsOMOP methods), `aggregate`, `assign`, or `error` when the profile
could not be listed.

</div>

</div>
