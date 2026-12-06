<div id="main" class="col-md-9" role="main">

# Execute a v1 plan with the legacy call of dsOMOPClient 2.10.2

<div class="ref-description section level2">

The execution of dsOMOPClient 2.10.2 (tag 2.10.2), unchanged: the same
v1 payload and arguments (no `commit_policy`), fresh destinations for
every reserved composite sibling, one assignment per site, removal of
the status symbol, the static output-component check with removal of
every freshly assigned output on failure, and the federation's factor
harmonisation. No publication status is read and nothing is revoked.

</div>

<div class="section level2">

## Usage

<div class="sourceCode">

``` r
.plan_execute_legacy(
  plan,
  out,
  symbol,
  session,
  conns,
  output_mode,
  server_method,
  harmonize_factors
)
```

</div>

</div>

<div class="section level2">

## Arguments

-   plan:

    A v1 plan (after the staged-mode preparation).

-   out:

    The caller's out mapping.

-   symbol:

    OMOP session symbol.

-   session:

    The OMOP session.

-   conns:

    DSI connections.

-   output_mode:

    `"memory"` or `"staged"`.

-   server_method:

    Assign method.

-   harmonize_factors:

    Logical.

</div>

<div class="section level2">

## Value

Invisibly, the resolved out mapping.

</div>

</div>
