<div id="main" class="col-md-9" role="main">

# Harmonize the concept-id columns of one server-side symbol

<div class="ref-description section level2">

Collects only metadata admitted by the existing factor-level transport,
reconciles A-27 identities and generated names, then applies a complete
shared contract at every retained site in memory or staged execution.
Unsafe or incomplete contracts fail publication. Changed vocabulary
evidence is reconciled once more before assignment. Older untagged
objects use the legacy level transport.

</div>

<div class="section level2">

## Usage

<div class="sourceCode">

``` r
.harmonizeOneSymbol(
  sym,
  conns,
  .retry = TRUE,
  .fingerprint = getOption("dsomop.fingerprint_levels", TRUE)
)
```

</div>

</div>

<div class="section level2">

## Arguments

-   sym:

    Character; per-site server symbols of one retained component.

-   conns:

    DSI connections restricted to that component's retained sites.

-   .retry:

    Internal flag allowing one evidence refresh.

</div>

<div class="section level2">

## Value

Permitted resolution text invisibly, for the client publication receipt.

</div>

</div>
