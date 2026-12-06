<div id="main" class="col-md-9" role="main">

# Connect to an OMOP CDM resource on DataSHIELD servers

<div class="ref-description section level2">

Establishes a connection to one or more OMOP CDM databases via
DataSHIELD. Assigns the resource server-side, initializes the OMOP
handle, retrieves capabilities, and returns an `omop_session` object.
This is the entry point for all dsOMOPClient operations.

</div>

<div class="section level2">

## Usage

<div class="sourceCode">

``` r
ds.omop.connect(
  resource,
  symbol = "omop",
  cdm_schema = NULL,
  vocab_schema = NULL,
  results_schema = NULL,
  temp_schema = NULL,
  strict = TRUE,
  conns = NULL,
  datasources = NULL
)
```

</div>

</div>

<div class="section level2">

## Arguments

-   resource:

    Character or named list; resource name(s). A single string applies
    to all servers; a named list maps server names to resource names.

-   symbol:

    Character; server-side symbol name (default: "omop").

-   cdm_schema:

    Character; CDM schema override (NULL uses server default).

-   vocab_schema:

    Character; vocabulary schema override (NULL uses server default).

-   results_schema:

    Character; results schema override (NULL uses server default).

-   temp_schema:

    Character; temp schema override (NULL uses server default).

-   strict:

    Logical; whether unknown/missing names in a named resource map are
    immediate mapping errors (`TRUE`) or warnings where possible.
    Transactional connection still requires a valid resource and
    successful initialization on every requested server regardless of
    this value.

-   conns:

    Deprecated alias of `datasources`, kept for backward compatibility
    (a one-time message names the new argument).

-   datasources:

    DataSHIELD connections (a named list of `DSConnection` objects).
    `NULL` (the default) uses the OMOP session's connections, or
    `DSI::datashield.connections_find()` when no session exists. See
    [dsomop_conventions](https://isglobal-brge.github.io/dsOMOPClient/reference/dsomop_conventions.md).

</div>

<div class="section level2">

## Value

An `omop_session` object (invisibly).

</div>

<div class="section level2">

## Details

Connection setup is all-or-none across the requested servers. The public
handle symbol must be absent everywhere, one resource must resolve for
every node, and capabilities plus transient-resource cleanup are
verified before the local session is recorded. Partial initialization is
closed and removed. Schema arguments are passed as literal call values,
never parsed into code.

Before assigning any resource, the client requires a complete
AggregateMethods inventory from every node. A method named `c`/`list`,
or an alias targeting `base::c`/`base::list`, aborts connection because
it can wrap and release an unreviewed protected object. This safety
preflight is mandatory even when `strict = FALSE`.

The connection is self-healing: the server-side OMOP database connection
auto-reconnects on demand, so a dropped or timed-out database connection
is transparently re-established on the next call. There is therefore no
need to keep the session warm with periodic pings during long idle
periods. Use `ds.omop.status` if you want to manually probe
connectivity.

</div>

<div class="section level2">

## See also

<div class="dont-index">

`ds.omop.disconnect`, `ds.omop.status`

</div>

</div>

<div class="section level2">

## Examples

<div class="sourceCode">

``` r
if (FALSE) { # \dontrun{
library(DSI)
builder <- newDSLoginBuilder()
builder$append(server = "server1", url = "https://opal.example.org",
               resource = "project.omop_cdm", driver = "OpalDriver")
conns <- datashield.login(builder$build())
session <- ds.omop.connect(resource = "project.omop_cdm",
                           datasources = conns)
} # }
```

</div>

</div>

</div>
