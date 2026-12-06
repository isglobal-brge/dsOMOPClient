<div id="main" class="col-md-9" role="main">

# Validate an extraction plan

<div class="ref-description section level2">

Sends the plan to each connected server for structural validation,
checking for missing required fields, invalid table references,
unsupported output types, and schema compatibility issues. This performs
a server-side check (via `omopPlanPreviewDS`) but does not execute the
plan or create any data. Use this to catch errors before calling
`ds.omop.plan.execute`. Multi-server validation first establishes or
revalidates the same strict schema/semantic harmonization contract used
by execution.

</div>

<div class="section level2">

## Usage

<div class="sourceCode">

``` r
ds.omop.plan.validate(
  plan,
  symbol = "omop",
  conns = NULL,
  type = "split",
  datasources = NULL
)
```

</div>

</div>

<div class="section level2">

## Arguments

-   plan:

    An `omop_plan` object.

-   symbol:

    Character; name of the OMOP session symbol on the server (default
    `"omop"`).

-   conns:

    Deprecated alias of `datasources`, kept for backward compatibility
    (a one-time message names the new argument).

-   type:

    Result view: `"split"` (default) or `"both"`. Previews are per
    server: `"both"` returns `pooled = NULL` with `meta$pooling_reason`,
    and `"combine"` stops before contacting the servers. See
    [dsomop_conventions](https://isglobal-brge.github.io/dsOMOPClient/reference/dsomop_conventions.md).

-   datasources:

    DataSHIELD connections (a named list of `DSConnection` objects).
    `NULL` (the default) uses the OMOP session's connections, or
    `DSI::datashield.connections_find()` when no session exists. See
    [dsomop_conventions](https://isglobal-brge.github.io/dsOMOPClient/reference/dsomop_conventions.md).

</div>

<div class="section level2">

## Value

A `dsomop_result` whose `$per_site` is the named list (one element per
server) returned by earlier versions; `res$<server>` still reaches one
server's payload. Each server's result is the preview payload, whose
`$validation` sub-list reports `valid` (logical), `errors`, `warnings`,
and `available_tables`. No raw rows or SQL are returned; the shared
preview payload can include only the optional disclosure-released person
count described in `ds.omop.plan.preview`.

</div>

<div class="section level2">

## Details

Note: `ds.omop.plan.validate` and `ds.omop.plan.preview` call the same
server endpoint (`omopPlanPreviewDS`) and therefore return the *same*
structure; the difference is only intent. Read the `$validation` element
(`valid`/`errors`/`warnings`) for a pass/fail check here, and the
`$outputs` element for the per-output detail under
`ds.omop.plan.preview`.

</div>

<div class="section level2">

## See also

<div class="dont-index">

`ds.omop.plan.preview`, `ds.omop.plan.execute`

</div>

</div>

<div class="section level2">

## Examples

<div class="sourceCode">

``` r
if (FALSE) { # \dontrun{
result <- ds.omop.plan.validate(my_plan)
# Check a specific server's pass/fail and messages
result$server1$validation$valid
result$server1$validation$errors
result$server1$validation$warnings
} # }
```

</div>

</div>

</div>
