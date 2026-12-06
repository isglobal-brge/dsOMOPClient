<div id="main" class="col-md-9" role="main">

# Browse the concept catalog with pagination

<div class="ref-description section level2">

Pages through the OMOP `concept` catalog on each connected server,
filtered by domain, vocabulary, concept class, standard status and
validity, using OFFSET/LIMIT pagination (page size capped server-side at
1000). Unlike `ds.omop.concept.search` this returns the total matching
count alongside the current page so callers can build pagination
controls. Vocabulary reference data carries no patient information, so
this reader is not disclosure-gated; the per-site pages are pooled by
set union. The pooled `total_count` is the sum of the per-site totals,
labelled as such: a concept present on several servers (shared
vocabularies usually are) counts once per server, so it is an upper
bound of the distinct concepts; `total_count_max`, the largest per-site
total, is a lower bound.

</div>

<div class="section level2">

## Usage

<div class="sourceCode">

``` r
ds.omop.concept.list(
  domain = NULL,
  vocabulary = NULL,
  concept_class = NULL,
  standard = NULL,
  valid = NULL,
  offset = 0,
  limit = 100,
  order = NULL,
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

-   domain:

    Character; filter by `domain_id` (e.g. `"Condition"`). `NULL` (the
    default) applies no domain filter.

-   vocabulary:

    Character; filter by `vocabulary_id` (e.g. `"SNOMED"`). `NULL` (the
    default) applies no vocabulary filter.

-   concept_class:

    Character; filter by `concept_class_id`. `NULL` (the default)
    applies no class filter.

-   standard:

    Character; filter by `standard_concept` value (e.g. `"S"`). `NULL`
    (the default) applies no standard filter.

-   valid:

    Logical; `TRUE` keeps only currently-valid concepts, `FALSE` only
    invalidated ones. `NULL` (the default) returns both.

-   offset:

    Integer; number of rows to skip (page start). Default `0`.

-   limit:

    Integer; page size (default `100`; capped at 1000 server-side).

-   order:

    Character; column to order by. `NULL` (the default) uses the server
    default (`concept_id`).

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

    Result view: `"both"` (default), `"split"`, or `"combine"`. See
    [dsomop_conventions](https://isglobal-brge.github.io/dsOMOPClient/reference/dsomop_conventions.md).

-   datasources:

    DataSHIELD connections (a named list of `DSConnection` objects).
    `NULL` (the default) uses the OMOP session's connections, or
    `DSI::datashield.connections_find()` when no session exists. See
    [dsomop_conventions](https://isglobal-brge.github.io/dsOMOPClient/reference/dsomop_conventions.md).

</div>

<div class="section level2">

## Value

A `dsomop_result`. `per_site` holds each server's
`list(rows, total_count, offset, limit)`; `pooled` is a list with `rows`
(the de-duplicated union of the page rows), `total_count` (the sum of
the per-site totals, an upper bound of the distinct concepts),
`total_count_max` (the largest per-site total, a lower bound),
`total_count_basis` (that label), `offset` and `limit`. Page rows retain
all released metadata columns, with `NA` for fields absent on a server.
Missing page rows or totals prevent pooling: `"both"` records
`meta$pooling_reason` and `"combine"` stops.

</div>

<div class="section level2">

## Examples

<div class="sourceCode">

``` r
if (FALSE) { # \dontrun{
# First page of SNOMED conditions, with the total available count
page <- ds.omop.concept.list(domain = "Condition", vocabulary = "SNOMED",
                             limit = 100)
page$pooled$total_count
nrow(page$pooled$rows)

# Next page
page2 <- ds.omop.concept.list(domain = "Condition", vocabulary = "SNOMED",
                              offset = 100, limit = 100)
} # }
```

</div>

</div>

</div>
