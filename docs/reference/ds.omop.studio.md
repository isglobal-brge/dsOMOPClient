<div id="main" class="col-md-9" role="main">

# Launch OMOP Studio

<div class="ref-description section level2">

Explore protected OMOP summaries, browse concepts and the analysis
catalog, and build, exchange and execute language-2 recipes on existing
DataSHIELD connections. Initialise the OMOP resource with
`ds.omop.connect()` first.

</div>

<div class="section level2">

## Usage

<div class="sourceCode">

``` r
ds.omop.studio(
  conns = NULL,
  symbol = "omop",
  launch.browser = interactive(),
  port = NULL,
  run = TRUE
)
```

</div>

</div>

<div class="section level2">

## Arguments

-   conns:

    Existing named DSI connections. `NULL` uses the connections of the
    OMOP session through the public readers. Explicit connections also
    enable the site selector in Settings.

-   symbol:

    Name of the existing OMOP session, default `"omop"`.

-   launch.browser:

    Whether to open a browser when running the app.

-   port:

    Optional Shiny listening port; `NULL` lets Shiny choose.

-   run:

    Run the app now. Set `FALSE` to return a Shiny app object for
    embedding or testing without contacting any servers.

</div>

<div class="section level2">

## Value

A Shiny app object when `run = FALSE`; otherwise the result of
`shiny::runApp()`.

</div>

<div class="section level2">

## Details

Studio uses the same public client functions as an R analyst. Results
retain their per-site and pooled views, disclosure metadata and refusal
messages. Missing or suppressed releases are never replaced with zero.
Executed data stay on the servers; Studio displays the returned output
handles and previews.

Studio requires shiny, bslib and dsBaseClient (\>= 6.3.0); install them
with `install.packages(c("shiny", "bslib", "dsBaseClient"))`. Published
factor tables also require dsBase methods on every selected server;
Settings and Overview report their availability. Closing Studio leaves
the supplied connections open. No credentials are stored by the app.

</div>

<div class="section level2">

## Examples

<div class="sourceCode">

``` r
if (FALSE) { # \dontrun{
# conns is an existing named list of DSI connections.
ds.omop.connect("omop_resource", datasources = conns)
ds.omop.studio(conns)
app <- ds.omop.studio(conns, run = FALSE)
} # }
```

</div>

</div>

</div>
