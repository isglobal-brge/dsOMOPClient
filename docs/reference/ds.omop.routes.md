<div id="main" class="col-md-9" role="main">

# Find the disclosure controls for an analysis question

<div class="ref-description section level2">

Gives a short guide from this client's route and pooling registries.
With an `analysis` id, reads the existing server catalogue metadata and
derives conditional routes from each server's registered release
contract and mode. No analysis or patient data are read. Runtime
availability is not tested.

</div>

<div class="section level2">

## Usage

<div class="sourceCode">

``` r
ds.omop.routes(
  question = NULL,
  analysis = NULL,
  scoped = FALSE,
  symbol = "omop",
  datasources = NULL
)

# S3 method for class 'omop_routes'
print(x, detail = c("short", "full"), ...)
```

</div>

</div>

<div class="section level2">

## Arguments

-   question:

    A question family: `"counts"`, `"distributions"`, `"crosstabs"`,
    `"models"`, `"survival"`, `"longitudinal"`, `"ohdsi"`, `"derived"`,
    or `"metadata"`. `NULL` lists all families; `analysis` selects the
    OHDSI/catalogue family automatically.

-   analysis:

    Optional catalogue id or unambiguous shorthand accepted by
    `ds.omop.analysis.get`. Omitting it keeps the guide offline.

-   scoped:

    Whether the proposed catalogue request supplies a cohort or
    workspace-table scope. This describes the request; it sends no scope
    data.

-   symbol:

    OMOP session symbol.

-   datasources:

    DataSHIELD connections, used only with `analysis`.

-   x:

    An `omop_routes` result.

-   detail:

    `"short"` (default) or `"full"`.

-   ...:

    Additional printing arguments.

</div>

<div class="section level2">

## Value

An `omop_routes` data frame with registry id, question family, API,
route, condition (`when`), reason (`why`), pooling method and server.
Printing is short by default; `print(x, detail = "full")` shows every
row. Unknown server route declarations produce refusal of guidance,
never an inferred privacy claim.

</div>

<div class="section level2">

## Details

This is prospective guidance. Execution applies the server's nfilter
settings. An assigned table still requires a reviewed aggregate or model
method before results can leave the server.

</div>

<div class="section level2">

## See also

<div class="dont-index">

`dsomop_route_guide`, `recipe_explain`, `ds.omop.analysis.get`,
`ds.omop.disclosure.settings`

</div>

</div>

<div class="section level2">

## Examples

<div class="sourceCode">

``` r
ds.omop.routes("counts")
#> Analysis routes — client registries (offline)
#>   counts: small-cell suppression.
#> Use print(x, detail = "full") for APIs, conditions and reasons.
#> Execution applies the current checks; this guide does not approve a release.
print(ds.omop.routes("models"), detail = "full")
#> Analysis routes — client registries (offline)
#>              id question                                  api        route
#>  private_models   models recipe_execute; dsBaseClient::ds.glm release_gate
#>                             when
#>  Final private table publication
#>                                                                                                                                                                                                        why
#>  Assign the analytic table privately, then use an approved modelling method. dsOMOP's final table gate is followed by that method's own disclosure checks; model coefficients keep that method's controls.
#>  pooling server
#>           local
#> Execution applies the current checks; this guide does not approve a release.
if (FALSE) { # \dontrun{
ds.omop.routes(analysis = "achilles.3", datasources = conns)
ds.omop.routes(analysis = "cm.effect_estimate", scoped = TRUE,
               datasources = conns)
} # }
```

</div>

</div>

</div>
