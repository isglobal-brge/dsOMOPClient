<div id="main" class="col-md-9" role="main">

# Legacy temporal-covariates and person-period presets lowered to v2

<div class="ref-description section level2">

Sources are the groups of variables reading the same rows, split by the
analyses each concept requests (`count` for count variables, `binary`
otherwise); the output's analyses are the requested ones unless
`options$analyses` names them. A source whose analyses differ from the
output's carries them in `source_analyses` (A-14), so only the declared
`(source, concept, analysis)` pairs are computed, each a covariate
identity of the server's registry (design 6.12).

</div>

<div class="section level2">

## Usage

<div class="sourceCode">

``` r
.v2_legacy_temporal_options(ctx, out, vars, context, format)
```

</div>

</div>

</div>
