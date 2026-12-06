<div id="main" class="col-md-9" role="main">

# Explain what a recipe produces

<div class="ref-description section level2">

By default, gives a short explanation of the outputs, their source data,
the selected population and the main privacy consequence. Use
`detail = "summary"` for the original technical overview or
`detail = "semantics"` for every node, default and rule. No counts or
SQL are shown. Explanation does not compile or execute an output.

</div>

<div class="section level2">

## Usage

<div class="sourceCode">

``` r
recipe_explain(
  recipe,
  detail = c("short", "summary", "semantics"),
  conns = NULL,
  symbol = "omop",
  offline = NULL,
  datasources = NULL
)
```

</div>

</div>

<div class="section level2">

## Arguments

-   recipe:

    An `omop_recipe`.

-   detail:

    `"short"` (default, a beginner-friendly overview), `"summary"` (the
    original technical overview), or `"semantics"` (every default and
    rule spelled out).

-   conns:

    Deprecated alias of `datasources`, kept for backward compatibility
    (a one-time message names the new argument).

-   symbol:

    OMOP session symbol used with `conns`.

-   offline:

    Logical or `NULL`. `TRUE` explains the recipe without contacting any
    server; `FALSE` asks the servers (through `datasources`, or the
    default connections when it is `NULL`). `NULL` (the default) keeps
    the earlier behaviour: offline unless connections are given.

-   datasources:

    DataSHIELD connections (a named list of `DSConnection` objects).
    `NULL` (the default) uses the OMOP session's connections, or
    `DSI::datashield.connections_find()` when no session exists. See
    [dsomop_conventions](https://isglobal-brge.github.io/dsOMOPClient/reference/dsomop_conventions.md).

</div>

<div class="section level2">

## Value

An `omop_recipe_explain` object: `$text` (character lines), `$selected`
(`"v1"` or `"v2"`), `$payload` (the selected wire plan), `$plan` (the
normalised plan, or `NULL` for an offline v1 explanation),
`$language_version` and `$semantic_version` (from `$plan$meta`, or
`NULL` when the normalised plan is unavailable), `$defaults` (a data
frame of the defaults relied on), `$digest` (the semantic digest, or
`NULL` when unavailable), `$server` (per-server explain payloads, when
`conns` is given) and `$refusal` (why execution on these servers would
be refused, if it would). Printing it shows the selected text.
`print(x, detail = "semantics")` shows the full explanation without
contacting the servers again.

</div>

<div class="section level2">

## Details

The plan explained is the plan execution would send (amendment A-14):
`recipe_explain()`, `recipe_validate`, `recipe_preview` and
`recipe_execute` share one plan-selection rule and, with `conns`, the
same target capabilities. A language-2 plan is explained from its normal
form with its semantic digest. A recipe that executes as its v1 plan is
explained from that v1 payload and the legacy rules it relies on;
offline its lowered IR and digest are not available (the server lowers
it), and its native rendering (`recipe_to_plan(version = 2)`) is never
presented as the executed plan. With connections (`datasources`), each
server whose profile publishes `omopPlanExplainDS` (dsOMOP 2.10.3)
receives the selected wire plan and reports its normalised IR,
compatibility variants and semantic digest (attached as `$server`). A
server whose profile does not publish it, and a call that fails, is
reported by site and changes nothing else. For a v1 plan the IR and
digest are taken from the servers that explained it when they agree;
otherwise they are reported unavailable (`$digest` is then `NULL`). The
execution route on these servers (the publication protocol, the legacy
call of a federation with an older server, or a refusal) is stated, and
a recipe they could not execute is still explained, with the refusal
reported.

With connections, a matching last-successful-publication receipt reports
permitted conflicts, chosen labels and versions. It uses only the factor
metadata already admitted for each retained component; explain does not
query category occurrence. Before publication those names are
unresolved.

</div>

<div class="section level2">

## See also

<div class="dont-index">

`recipe_lint`, `recipe_to_plan`

</div>

</div>

<div class="section level2">

## Examples

<div class="sourceCode">

``` r
if (FALSE) { # \dontrun{
recipe_explain(recipe)
recipe_explain(recipe, detail = "summary")
explanation <- recipe_explain(recipe)
print(explanation, detail = "semantics")
} # }
```

</div>

</div>

</div>
