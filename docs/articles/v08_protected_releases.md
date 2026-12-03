<div id="main" class="col-md-9" role="main">

# Protected releases and pooling

<div class="section level2">

## Dedicated sticky privacy releases

Protected releases concern the OHDSI community tools integrated in
dsOMOP (Achilles, OHDSI results tables, the analysis catalogue and
QueryLibrary). Connecting, loading, filtering, factors, merges, cohorts
and core exploration continue under their standard DataSHIELD controls.
Community tools default to `dsomop.tools.mode = "auto"`; the client
cannot bypass the server’s policy.

There are two protected routes. `fixed_synopsis` uses a declared bounded
vector for one automatic dataset generation. Its finite epsilon and
delta zero apply before the exact support gates. `realised_sticky`
reuses secret fingerprints of bounded contributions; it is heuristic and
claims no mechanism epsilon or delta. Neither route claims privacy for
the whole API transcript. `meta$protection` and `meta$privacy` identify
the applicable route. DP-only mode (`dsomop.tools.mode = "dp"` or
`dsomop.dp.exclusive = TRUE`) admits only supported fixed-synopsis
routes. Missing protected components never fall back to exact versions
of those components.

The service is enabled by default and needs no custodian configuration
for correct operation. The server owns its persistent noise root and
pseudonym key. For fixed-synopsis requests it recomputes the
person-membership generation inside the request’s database snapshot; no
per-session generation cache is used. Updates to clinical values without
a membership change are not a new generation: contribution fingerprints
still track changed components, and cross-version inference remains a
stated residual. The public `snapshot_id` is optional display metadata
with no effect on admission or noise. A privacy epoch is optional
hardening, not an update workflow or transcript guarantee.

Use `ds.omop.dp.prepare()` to produce an authenticated person-local
table from a reviewed plan/recipe, or use a supported community-tool
loader. Then inspect the service and request a bounded statistic:

<div id="cb1" class="sourceCode">

``` r
ds.omop.dp.status(datasources = conns)

privacy <- omop_privacy(
  "numeric_histogram",
  variable = "measurement_date",
  breaks = c("2025-01-01", "2025-04-01", "2025-07-01", "2026-01-01"),
  reducer = "records",
  max_contributions = 2L,
  order_by = "measurement_date"
)
result <- ds.omop.dp.release(
  "tool_output", privacy, datasources = conns, format = "long"
)
```

</div>

The client cannot choose epsilon, a seed, nonce, epoch or reroll.
Categorical requests select views of complete registered public domains;
positive binary masks and nonmissing denominators select cells of the
same protected basis. Numeric/date bins coarsen a common atom basis.
Pooling sums compatible signed components once and applies the same
complete-basis projection as the server. Crossed hierarchy and nested
histogram displays preserve both parent margins. Their versioned Dykstra
algorithm keeps converged results; after its iteration limit, a
deterministic feasible repair preserves nonnegativity and margins
without claiming an exact L2 projection. Grouped-time Cox cells share
the pooled C6 event and non-event totals. Interaction C6/C8 pooling
retains the complete signed atomic family, projects it against the arm
parents, then derives each requested subgroup or age view. Pooled
supplemental rows and cells carry `family`, `view` and `subgroup_kind`
identifiers. C8 family cells use finite IPF with a feasible margin
repair; this display is not claimed to be an exact KL or L2 projection.
Missing or incompatible status mappings and family definitions are
refused. Effect estimates continue to use inverse-variance meta-analysis
of per-site fits. Weighted record histograms reconcile to a protected
record total, never a person total. Unregistered record scales expose
coarse histograms and interval quantiles with explicit tail-censoring
flags instead of invented bounded means. Recurrent event-time `persons`
counts distinct contributors among the same K-capped occurrences using a
complete interval-presence vector (sensitivity 3K). Its static fractions
are N/R .2 each, A/B/C .1 each and P .3. Pooling sums signed presence
coordinates and applies the server’s radial feasibility projection;
coarse persons are never sums of finer person counts. Retreat toward the
projection’s event-mass anchor can add bias.

Use matching client and server releases. During a coordinated upgrade,
`type = "split"` keeps labelled per-site results; protected pooling
refuses incompatible contracts. See
[NEWS](https://isglobal-brge.github.io/dsOMOPClient/news/index.html) for
legacy-server migration and compatibility options.

There is no lifetime privacy budget, query quota, privacy accountant or
history-based admission. Equivalent supported views reuse protected
components; distinct overlapping scopes and changes in data/mechanism
can still support inference. Exact support gates and other enabled
DataSHIELD methods remain outside any fixed-vector guarantee. Protected
pooling also requires distinct logical source identifiers: two
connections to one logical node are refused, and coincidentally equal
answers do not establish source independence.

See `?omop_privacy` and `?ds.omop.dp.release` for the primitives and
reducers, and the paired [disclosure-control
contract](https://github.com/isglobal-brge/dsOMOP/blob/main/DISCLOSURE_CONTROL.md)
for guarantees, residuals and utility costs.

</div>

</div>
