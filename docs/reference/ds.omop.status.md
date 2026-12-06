<div id="main" class="col-md-9" role="main">

# Get OMOP session status

<div class="ref-description section level2">

Pings each connected server and returns the current session status
including capabilities, server versions, and any connection errors.

</div>

<div class="section level2">

## Usage

<div class="sourceCode">

``` r
ds.omop.status(symbol = "omop", datasources = NULL)
```

</div>

</div>

<div class="section level2">

## Arguments

-   symbol:

    Character; session symbol (default: "omop").

-   datasources:

    DataSHIELD connections to ping. `NULL` (the default) uses the
    session's connections. See
    [dsomop_conventions](https://isglobal-brge.github.io/dsOMOPClient/reference/dsomop_conventions.md).

</div>

<div class="section level2">

## Value

Named list with symbol, servers, capabilities, ping results, and errors.
`ping` has one entry per server: that server's ping answer, or
`list(error = <message>)` for a server that did not answer.

</div>

<div class="section level2">

## Examples

<div class="sourceCode">

``` r
if (FALSE) { # \dontrun{
status <- ds.omop.status("omop")
status$ping
} # }
```

</div>

</div>

</div>
