<div id="main" class="col-md-9" role="main">

# Record execute-produced symbols on the stored session

<div class="ref-description section level2">

After a plan or recipe execution, stamps the produced server-side
symbols onto the `omop_session` held in `.dsomop_client_env` so the
manipulation wrappers can default their target symbol to the most recent
output. Updates `session$outputs` (accumulated, de-duplicated) and
`session$last_output` (the final symbol of this execution), then
persists the session back into the registry. Never throws: a missing
session simply skips recording.

</div>

<div class="section level2">

## Usage

<div class="sourceCode">

``` r
.record_session_outputs(symbol, out)
```

</div>

</div>

<div class="section level2">

## Arguments

-   symbol:

    Character; the session symbol used for the execution.

-   out:

    Named list of exact produced component symbols, or a character
    vector for backwards-compatible internal use.

</div>

<div class="section level2">

## Value

`NULL` invisibly.

</div>

</div>
