<div id="main" class="col-md-9" role="main">

# Assign one server-side symbol atomically across a federation

<div class="ref-description section level2">

Assign one server-side symbol atomically across a federation

</div>

<div class="section level2">

## Usage

<div class="sourceCode">

``` r
.assign_expr_atomic(
  conns,
  newobj,
  expr,
  context,
  session_symbol = NULL,
  required_symbols = character(0)
)
```

</div>

</div>

<div class="section level2">

## Arguments

-   conns:

    Named DataSHIELD connections.

-   newobj:

    Destination symbol, which must not already exist.

-   expr:

    Unevaluated assign expression.

-   context:

    Human-readable operation label.

-   session_symbol:

    Optional local OMOP session name to update after commit.

-   required_symbols:

    Source symbols that must exist on every server.

</div>

<div class="section level2">

## Value

\`newobj\`, invisibly.

</div>

</div>
