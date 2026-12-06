<div id="main" class="col-md-9" role="main">

# 31. Interoperable covariates, risk windows and results

<div class="learn-box">

**What you will learn**

Preserve FeatureExtraction identities, exchange exact risk-window
conventions, retain complete result keys and prepare released
negative-control estimates.

</div>

**You need:** an existing localhost Opal session with
`omop.questionnaire_ohdsi` attached and `conns`. It includes two
teaching exposure cohorts, IDs **1** and **2**, and reviewed aggregate
result tables. These are synthetic inputs for learning the interfaces,
not an effectiveness study.

<div class="section level2">

## Declare selected FeatureExtraction covariates

Settings describe covariate definitions. They do not download all
observed covariates. Select the analysis and public concepts you need,
then evaluate them privately in an indexed recipe.

<div id="cb1" class="sourceCode">

``` r
settings <- omop_feature_settings(list(MeasurementValueLongTerm = TRUE,
  DemographicsAge = TRUE, longTermStartDays = -365L, endDays = -1L))
weight <- omop_fe_covariate(settings, analysis_id = 706L,
  concept_id = 950002L, unit_concept_id = 9529L)
age <- omop_fe_covariate(settings, analysis_id = 2L)
references <- omop_fe_references(list(weight, age))
references$covariateRef[c("column", "covariateId", "analysisId", "conceptId",
  "unitConceptId", "namespace")]
```

</div>

Analysis 706 selects the declared numeric measurement definition;
analysis 2 is demographic age. The references describe requested
covariates, not which patients have a measurement. `unitConceptId`
preserves the full unit identity. Names in this reference describe
declarations rather than observed vocabulary labels. `analysisRef`
retains the definition and `timeRef` retains temporal bins.

<div id="cb2" class="sourceCode">

``` r
omop_fe_id(706L, 950002L, kind = "numeric", unit_concept_id = 9529L)
```

</div>

The numeric encoding is concept × 1,000,000 + (unit modulo 1,000) ×
1,000 + analysis. A domain concept covariate instead uses concept ×
1,000 + analysis. Other families have category, range or hashed
coded-result identities. Use `omop_fe_id()` rather than inventing an ID
from a column name.

Some encodings can collide. The private calculation still selects the
declared full unit or concept/value pair; it never chooses a winner from
observed patients. Colliding declarations cannot share one reference
namespace. Keep the full reference records, not just the encoded number.

<div id="cb3" class="sourceCode">

``` r
features <- omop_recipe(
  populations = omop_population("visitors", index = omop_index(
    omop_event("visit_occurrence", 9202L))),
  variables = list(weight, age),
  outputs = omop_output("features", rows = "visitors", format = "wide"))
recipe_execute(features, out = c(features = "D_fe"), datasources = conns)
dsBaseClient::ds.mean("D_fe$fe_950002529706", type = "combine",
  datasources = conns)$Global.Mean
```

</div>

The constructor names its column `fe_950002529706`, preserving its
declared identity. Keep those names by passing the variables as an
unnamed list. The mean baseline weight is 80 kg among the 36 first-visit
episodes. This result comes from the selected FeatureExtraction
definition; using a similar native variable name does not establish
semantic equivalence.

</div>

<div class="section level2">

## Preserve the temporal namespace

<div id="cb4" class="sourceCode">

``` r
temporal <- omop_feature_settings(list(temporal = TRUE, ConditionOccurrence = TRUE,
  temporalStartDays = c(-365L, -30L), temporalEndDays = c(-31L, -1L)))
history <- omop_fe_covariate(temporal, analysis_id = 101L,
  concept_id = 900201L, time_id = 2L)
omop_fe_references(list(history))$timeRef
```

</div>

The second interval is days −30 through −1, inclusive. Standard,
temporal, annual and sequence definitions have separate namespaces.
Sequence buckets use their declared date-part arithmetic, so they are
not interchangeable with fixed day windows. Annual mode supports its
declared domain-concept analyses; unsupported or inconsistent settings
refuse. Supplied SQL or R extractors are not executed by the settings
importer.

</div>

<div class="section level2">

## Exchange time at risk without changing the day count

A pair of offsets is incomplete unless you also know its anchors,
inclusive or elapsed day convention, minimum duration and censoring
rules.

<div id="cb5" class="sourceCode">

``` r
risk <- omop_import_time_at_risk(list(riskWindowStart = 1L, riskWindowEnd = 60L,
  startAnchor = "cohort start", endAnchor = "cohort start",
  maxDaysAtRisk = 30L, minDaysAtRisk = 1L, removeSubjectsWithPriorOutcome = FALSE), package = "CohortMethod")
risk[c("min_days", "max_days", "observation_anchor")]
```

</div>

CohortMethod’s maximum caps the end at risk start + 30. Both ends are
inclusive, so this permits **31 days**, before observation or
next-window censoring. The imported native maximum retains those 31
days. Minimum duration is assessed on the full risk interval before an
outcome shortens follow-up. Import adds no death censoring unless
represented explicitly.

<div id="cb6" class="sourceCode">

``` r
risk_study <- omop_recipe(
  populations = omop_population("visitors", index = omop_index(
    omop_event("visit_occurrence", 9202L))),
  outputs = omop_output("risk", rows = "visitors", format = "survival",
    options = omop_time_at_risk_options(risk,
      outcomes = list(event = omop_event("condition_occurrence", 900201L)))))
recipe_execute(risk_study, out = c(risk = "D_risk"), datasources = conns)
dsBaseClient::ds.mean("D_risk$time_at_risk", type = "combine",
  datasources = conns)$Global.Mean
```

</div>

Here the mean full risk interval is 31 days. `time_at_risk` records
duration before outcome censoring; `follow_up_days` stops at the first
qualifying outcome. These are private columns. Ordinary native
elapsed-day survival outputs use a different default convention; do not
compare the two by column name alone.

The imported observation period contains the index. Prior-outcome
exclusion, when requested, uses the open interval from index minus
lookback to risk start. Next-window censoring ends the previous interval
one day before the next start. The imported ordering can depend on
relative start offsets and ties, so retain the same cohort-row ordering
for cross-tool comparisons.

<div id="cb7" class="sourceCode">

``` r
omop_export_time_at_risk(risk, package = "CohortMethod")
```

</div>

For IncidencePrevalence,
`omop_import_time_at_risk(c(0, Inf), package = "IncidencePrevalence")`
describes inclusive, nonnegative target-entry offsets capped at
observation and cohort end. It exchanges the denominator’s risk
convention; eligibility, washouts, recurrent outcomes and calendar
incidence estimators still require their own definitions. Reverse
conversion refuses controls that cannot be represented exactly.

</div>

<div class="section level2">

## Respect the result-table allowlist

Inspect the reviewed physical tables before requesting a result:

<div id="cb8" class="sourceCode">

``` r
ds.omop.ohdsi.tables(datasources = conns)
```

</div>

Stored model exports such as `cm_result` and SCCS internals are closed.
Their schemas cannot establish the person support and fitting controls
required for release. Settings, projections and filters cannot reopen
these tables. Use an admitted native analysis when it computes the
statistic under dsBase controls.

<div id="cb9" class="sourceCode">

``` r
ds.omop.analysis.run("dsomop:hades.characterization.target_counts",
  datasources = conns)$per_site[[1]]
```

</div>

Reviewed count tables retain their database, setting and target
identities. Every nonzero cell needs its own row and distinct-person
support. A small cell withholds the complete table at that centre.
Complete identities and compatible study definitions are still required
before combining released counts.

</div>

<div class="section level2">

## Declare negative controls as study assumptions

A negative-control outcome assumes a true relative risk of one, or log
relative risk zero. Selecting an outcome with a convenient observed
estimate does not justify that assumption. The following concepts are
teaching placeholders; a real protocol needs a scientifically justified
control set.

<div id="cb10" class="sourceCode">

``` r
controls <- list(
  omop_negative_control(20L, concepts = 900201L, descendants = FALSE),
  omop_negative_control(21L, concepts = 900202L, descendants = FALSE))
```

</div>

Compute native estimates from the exposure cohorts:

<div id="cb11" class="sourceCode">

``` r
native <- ds.omop.negative_controls(controls, target_id = 1L, comparator_id = 2L,
  params = list(model_type = "poisson"), datasources = conns)
native
```

</div>

Each centre applies the native effect analysis and its dsBase support
checks separately for every outcome. The result states the analysis
definition; it does not imply a propensity-adjusted CohortMethod
estimate. Withheld estimates remain missing.

For empirical calibration, select compatible finite log estimates and
standard errors from one centre, analysis and comparison, then use
`EmpiricalCalibration::fitNull()` and
`EmpiricalCalibration::calibrateP()` on the client. Several
scientifically justified controls are needed. A single available control
cannot support a meaningful calibration exercise.

</div>

<div class="section level2">

## Exercise: is a shared covariate ID enough?

Two records have the same encoded numeric covariate ID but different
full unit IDs. Can they be combined?

Solution

No. The numeric encoding uses the unit modulo 1,000, which can collide.
Compare full unit identities, namespace, selected definition and time
reference. Keep colliding declarations in separate reference namespaces
rather than choosing a unit from the observed data.

**Next:** [32. Working in OMOP
Studio](https://isglobal-brge.github.io/dsOMOPClient/articles/book-32-studio.md).

</div>

</div>
