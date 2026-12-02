# Get unified analysis catalog entry metadata

Returns full metadata for a single catalog entry: its parameter specs,
compute kind, disclosure spec, and scoping capabilities. Use it to
discover an entry's parameters and to check whether it accepts
cohort/table scoping before running it. The pooled view is the metadata
every server returned identically; otherwise `$pooled` is `NULL` with
`meta$pooling_reason`. Execution requires identical metadata from every
server; a mixed-version or partially unavailable federation fails closed
in `ds.omop.analysis.run`.

## Usage

``` r
ds.omop.analysis.get(
  name,
  symbol = "omop",
  conns = NULL,
  type = "both",
  datasources = NULL
)
```

## Arguments

  - name:
    
    Character; the entry id (e.g. `"dsomop:achilles.401"`) or a
    shorthand for it (native id without the `"dsomop:"` prefix, or a
    unique id suffix; an ambiguous shorthand errors with the
    candidates).

  - symbol:
    
    Character; the session symbol used when the OMOP connection was
    initialised (default: `"omop"`).

  - conns:
    
    Deprecated alias of `datasources`, kept for backward compatibility
    (a one-time message names the new argument).

  - type:
    
    Result view: `"both"` (default), `"split"`, or `"combine"`;
    dsBaseClient-style aliases are accepted. A pooled view requires
    equal metadata. See
    [dsomop\_conventions](https://isglobal-brge.github.io/dsOMOPClient/reference/dsomop_conventions.md).

  - datasources:
    
    DataSHIELD connections (a named list of `DSConnection` objects).
    `NULL` (the default) uses the OMOP session's connections, or
    `DSI::datashield.connections_find()` when no session exists. See
    [dsomop\_conventions](https://isglobal-brge.github.io/dsOMOPClient/reference/dsomop_conventions.md).

## Value

A `dsomop_result` object. The pooled element is a named list with the
entry's `name`, `description`, `domain`, `mode`, `params`,
`compute_kind`, `disclosure`, `scope`, `adapter`, and the inert
client-side `plot` recipe (`NA` in the pooled view when the entry ships
none). Other unavailable optional metadata fields likewise remain `NA`.
External packs also expose their pinned package/version and closed
output contract, so federated execution can require exact metadata
equality across nodes.

## See also

`ds.omop.analysis.list`, `ds.omop.analysis.run`

## Examples

``` r
if (FALSE) { # \dontrun{
meta <- ds.omop.analysis.get("dsomop:achilles.401")
meta$pooled$params
meta$pooled$mode
} # }
```
