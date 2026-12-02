# Find the protection route for an analysis question

Gives a short guide from this client's route and pooling registries.
With an `analysis` id, reads the existing server catalogue metadata and
derives conditional routes from each server's registered release
contract and mode. No analysis is run and no support, patient values,
noise keys or private membership generations are requested. Runtime
availability is not tested.

## Usage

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

## Arguments

  - question:
    
    A question family: `"counts"`, `"distributions"`, `"crosstabs"`,
    `"models"`, `"survival"`, `"longitudinal"`, `"ohdsi"`, `"derived"`,
    or `"metadata"`. `NULL` lists all families; `analysis` selects the
    OHDSI/catalogue family automatically.

  - analysis:
    
    Optional catalogue id or unambiguous shorthand accepted by
    `ds.omop.analysis.get`. Omitting it keeps the guide offline.

  - scoped:
    
    Whether the proposed catalogue request supplies a cohort or
    workspace-table scope. This describes the request; it sends no scope
    data.

  - symbol:
    
    OMOP session symbol.

  - datasources:
    
    DataSHIELD connections, used only with `analysis`.

  - x:
    
    An `omop_routes` result.

  - detail:
    
    `"short"` (default) or `"full"`.

  - ...:
    
    Additional printing arguments.

## Value

An `omop_routes` data frame with registry id, question family, API,
route, condition (`when`), reason (`why`), pooling method and server.
Printing is short by default; `print(x, detail = "full")` shows every
row. Unknown server route declarations produce refusal of guidance,
never an inferred privacy claim.

## Details

This is prospective guidance. Execution and the protection label on the
actual release remain authoritative. Fixed-synopsis DP concerns its
bounded vector only; exact support gates and the complete API transcript
are outside that guarantee. Realised-sticky noise is heuristic and is
never labelled formal DP. Assigning a table does not guarantee that a
subsequent model or aggregate will be releasable.

## See also

`dsomop_route_guide`, `recipe_explain`, `ds.omop.analysis.get`,
`ds.omop.dp.status`

## Examples

``` r
ds.omop.routes("counts")
print(ds.omop.routes("models"), detail = "full")
if (FALSE) { # \dontrun{
ds.omop.routes(analysis = "achilles.3", datasources = conns)
ds.omop.routes(analysis = "cm.effect_estimate", scoped = TRUE,
               datasources = conns)
} # }
```
