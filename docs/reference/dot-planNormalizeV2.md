<div id="main" class="col-md-9" role="main">

# Normalise a version-2 plan: every default expanded exactly once

<div class="ref-description section level2">

Rules (amendment A-11), in this order: an absent root \`options\` is
\`\` and absent registries are \`\`; the schema \`default\` keywords are
applied in the branch each instance matches; an absent \`publish\` is
the output names in declaration order; an \`index\`/\`criteria\`
population without \`coverage\` takes \`options.coverage\`, else
unique/drop/drop/0 (\`on_missing = "keep"\` when its
\`index.restrict_to_observation\` is false); an output without \`grain\`
takes \`episode\` when its rows population is indexed and \`person\`
otherwise; a \`wide\` output with \`columns: null\` takes every variable
in declaration order; a \`survival\` output without \`event_order\`
takes \`first\` for survival/competing_risk and \`all\` otherwise, and
without \`outcome_mode\` takes \`composite\` for survival and \`named\`
otherwise. No other field is added and none is removed; the result is a
fixed point.

</div>

<div class="section level2">

## Usage

<div class="sourceCode">

``` r
.planNormalizeV2(plan, schema = NULL)
```

</div>

</div>

<div class="section level2">

## Arguments

-   plan:

    A version-2 plan (a parsed JSON list or a plan object).

-   schema:

    Optional parsed plan-v2 schema (the packaged one by default).

</div>

<div class="section level2">

## Value

The normalised plan as a plain list (no S3 classes).

</div>

</div>
