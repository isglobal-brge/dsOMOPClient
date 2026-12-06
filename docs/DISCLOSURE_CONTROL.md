<div id="main" class="col-md-9" role="main">

# Disclosure and pooling contract

<div id="disclosure-and-pooling-contract" class="section level1">

The server admits only the fixed SAFE catalogue and applies dsBase
controls at each centre before returning any result. Counts are exact
after the whole table or stratum passes `nfilter.tab`; record counts
also need enough distinct persons. Closed items refuse in every split,
combine and both mode, regardless of options.

Client pooling uses only released site results. Missing or suppressed
sites make a complete pooled value unavailable. Analysis and
DataQualityDashboard network views can report a partial value only with
the contributing and omitted centre names. Quantiles use the dsBase
count-weighted approximation; histograms use its shared bounds and the
selected dsBase method. No client recomputes a suppressed cell from a
total or adds revealing margins.

The DQD network view reports pass, fail, suppressed and not-served
centres for each pinned check. Pooled violation shares use only released
two-cell tables and are labelled partial whenever a centre did not
release its table. Institutional metadata from CDM_SOURCE is capped by
`nfilter.string` and contains standard CDM_SOURCE fields only.

See the server’s `inst/disclosure-inventory.csv` for every item and its
dsBase equivalent. The server alone can restrict availability further;
it cannot reopen an item classified DISCLOSIVE.

Calendar-derived cells and levels use calendar months or coarser
precision. Exact-date typed summaries except monthly histograms,
categorical date profilers, and partial-calendar-period date windows
refuse independently of settings. The server centrally checks declared
count partitions and attrition sequences; multiple-count or ratio
outputs require reviewed relations or an independent-count reason. SCCS
counts one exposure coefficient against case-period rows deliberately
following dsSurvival’s conditioned-strata precedent, an exception to
counting fallback case indicators as glmDS1 parameters. Binary
responses, predictors and offsets still require supported classes on
every fitted design. The SCCS fallback also checks its explicitly fitted
case-indicator columns; its parameter-count exception does not exempt
binary-class checks.

The server checks actual numeric return fields against reviewed schemas
in all catalogue, native, physical and core paths. Every registered core
aggregate must have a schema and a return guard. New count or ratio
fields are refused until their roles and relations (or a reviewed
independent-count reason) are declared. Refusal diagnostics, including
external analysis-pack contracts, omit the result’s own column names.
MDRR and both CM result aliases check each arm’s non-case complement.
Achilles servers read one analysis per request (person-unit analyses
nest by definition); `ds.omop.achilles.results()` and
`ds.omop.achilles.distribution()` therefore send one request per
analysis ID, and differences between separate requests remain the
ordinary DataSHIELD residual. Legacy plan previews compare every listed
table with the CDM’s persons, read privately when `person` is not
listed. Concept drilldowns withhold a part (calendar years, people with
a numeric value, records with a categorical value) whose difference from
the concept’s totals is unsupported.

All nine assign producers retain post-policy date grain, including
untyped legacy calendar domains: absolute dates have day grain, bins
retain their width, and relative values are durations. Table verbs never
coarsen a date grain: a bound, joined, filtered, selected or mutated
table records the finest grain of its inputs. Legacy plans using weekly
date bins now fail at execution when their calendar levels would be
published. Weekly calendar labels cannot be released through categorical
summaries or factor-level reports. The current item inventory is also
distributed in this package’s `inst/disclosure-inventory.csv`.

</div>

</div>
