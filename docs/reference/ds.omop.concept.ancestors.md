<div id="main" class="col-md-9" role="main">

# Get a concept's ancestors and descendants (hierarchy)

<div class="ref-description section level2">

Returns both the ancestors and descendants of one or more concept IDs
from the OMOP `concept_ancestor` table on each connected server, in a
single frame tagged with a `direction` column (`"ancestor"` or
`"descendant"`) and `levels_of_separation`. This is the Athena/ATLAS
hierarchy ("relationships" tree) view. Vocabulary reference data carries
no patient information, so this reader is not disclosure-gated and the
per-site frames are pooled by set union.

</div>

<div class="section level2">

## Usage

<div class="sourceCode">

``` r
ds.omop.concept.ancestors(
  concept_ids,
  symbol = "omop",
  conns = NULL,
  execute = TRUE,
  type = "both",
  datasources = NULL
)
```

</div>

</div>

<div class="section level2">

## Arguments

-   concept_ids:

    Integer or numeric vector of concept IDs to expand the hierarchy for
    (e.g., `c(201826)`).

-   symbol:

    Character; the session symbol used when the OMOP connection was
    initialised (default: `"omop"`).

-   conns:

    Deprecated alias of `datasources`, kept for backward compatibility
    (a one-time message names the new argument).

-   execute:

    Logical; if `FALSE`, returns a dry-run `dsomop_result` containing
    only the reproducible R code without contacting the servers.

-   type:

    Result view: `"both"` (default), `"split"`, or `"combine"`. The
    pooled view is the de-duplicated union of the servers' rows (shared
    reference data, no patient counts); it is `NULL` with
    `meta$pooling_reason` when a server did not answer. See
    [dsomop_conventions](https://isglobal-brge.github.io/dsOMOPClient/reference/dsomop_conventions.md).

-   datasources:

    DataSHIELD connections (a named list of `DSConnection` objects).
    `NULL` (the default) uses the OMOP session's connections, or
    `DSI::datashield.connections_find()` when no session exists. See
    [dsomop_conventions](https://isglobal-brge.github.io/dsOMOPClient/reference/dsomop_conventions.md).

</div>

<div class="section level2">

## Value

A `dsomop_result`. `per_site` holds each server's frame (with
`direction` and `levels_of_separation`); `pooled` is the de-duplicated
union across servers.

</div>

<div class="section level2">

## Examples

<div class="sourceCode">

``` r
if (FALSE) { # \dontrun{
tree <- ds.omop.concept.ancestors(201826)
tree$pooled                       # union across sites
subset(tree$pooled, direction == "ancestor")
} # }
```

</div>

</div>

</div>
