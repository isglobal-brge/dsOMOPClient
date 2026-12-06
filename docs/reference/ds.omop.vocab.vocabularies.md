<div id="main" class="col-md-9" role="main">

# List the vocabularies available on each server

<div class="ref-description section level2">

Returns the distinct vocabularies from the OMOP `vocabulary` table on
each connected server (falling back to distinct `vocabulary_id` values
on `concept` when the vocabulary table is not loaded). Vocabulary
reference data carries no patient information, so this reader is not
disclosure-gated and the per-site frames are pooled by set union (a
vocabulary may exist on several servers).

</div>

<div class="section level2">

## Usage

<div class="sourceCode">

``` r
ds.omop.vocab.vocabularies(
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

A `dsomop_result`. `per_site` holds each server's vocabulary frame;
`pooled` is the de-duplicated union across servers. It retains every
released column, using `NA` for metadata missing from a server's
fallback frame.

</div>

<div class="section level2">

## Examples

<div class="sourceCode">

``` r
if (FALSE) { # \dontrun{
vocabs <- ds.omop.vocab.vocabularies()
vocabs$pooled
} # }
```

</div>

</div>

</div>
