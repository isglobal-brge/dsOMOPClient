<div id="main" class="col-md-9" role="main">

# Validate a recipe on the server

<div class="ref-description section level2">

Compiles a recipe to a plan and calls `ds.omop.plan.validate`.

</div>

<div class="section level2">

## Usage

<div class="sourceCode">

``` r
recipe_validate(
  recipe,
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

-   recipe:

    An `omop_recipe` object.

-   symbol:

    Character; OMOP session symbol on the server (default `"omop"`).

-   conns:

    Deprecated alias of `datasources`, kept for backward compatibility
    (a one-time message names the new argument).

-   type:

    Result view: `"split"` (default) or `"both"`; see
    `ds.omop.plan.validate`.

-   datasources:

    DataSHIELD connections (a named list of `DSConnection` objects).
    `NULL` (the default) uses the OMOP session's connections, or
    `DSI::datashield.connections_find()` when no session exists. See
    [dsomop_conventions](https://isglobal-brge.github.io/dsOMOPClient/reference/dsomop_conventions.md).

</div>

<div class="section level2">

## Value

A `dsomop_result` from `ds.omop.plan.validate`: its `$per_site` is the
named list of server-side validation results returned by earlier
versions, and `res$<server>` still reaches one server's result.

</div>

<div class="section level2">

## See also

<div class="dont-index">

`recipe_preview`, `recipe_execute`, `recipe_to_plan`

</div>

</div>

<div class="section level2">

## Examples

<div class="sourceCode">

``` r
if (FALSE) { # \dontrun{
validation <- recipe_validate(recipe)
} # }
```

</div>

</div>

</div>
