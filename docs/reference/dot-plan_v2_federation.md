<div id="main" class="col-md-9" role="main">

# Bind (or re-check) the multi-server contract of a v2 plan

<div class="ref-description section level2">

The contract binds the plan's semantic digest (section 4.4: the
federation harmonisation signature and the publication metadata bind the
same digest), the participating servers and the schema snapshot of every
table the plan needs. It is stored as the plan's `"harmonization"`
attribute, never inside the wire plan (whose schema is closed).

</div>

<div class="section level2">

## Usage

<div class="sourceCode">

``` r
.plan_v2_federation(plan, symbol, conns)
```

</div>

</div>

</div>
