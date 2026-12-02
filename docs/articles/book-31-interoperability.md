# 31\. Interoperable covariates, risk windows and results

**What you will learn**

Preserve FeatureExtraction identities, exchange exact risk-window
conventions, retain complete result keys and prepare released
negative-control estimates.

**You need:** an existing localhost Opal session with
`omop.questionnaire_ohdsi` attached and `conns`. It includes two
teaching exposure cohorts, IDs **1** and **2**, and reviewed aggregate
result tables. These are synthetic inputs for learning the interfaces,
not an effectiveness study.

## Declare selected FeatureExtraction covariates

Settings describe covariate definitions. They do not download all
observed covariates. Select the analysis and public concepts you need,
then evaluate them privately in an indexed recipe.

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

| column           |  covariateId | analysisId | conceptId | unitConceptId | namespace       |
| :--------------- | -----------: | ---------: | --------: | ------------: | :-------------- |
| fe\_950002529706 | 950002529706 |        706 |    950002 |          9529 | PrespecAnalyses |
| fe\_1002         |         1002 |          2 |         0 |            NA | PrespecAnalyses |

Analysis 706 selects the declared numeric measurement definition;
analysis 2 is demographic age. The references describe requested
covariates, not which patients have a measurement. `unitConceptId`
preserves the full unit identity. Names in this reference describe
declarations rather than observed vocabulary labels. `analysisRef`
retains the definition and `timeRef` retains temporal bins.

``` r
omop_fe_id(706L, 950002L, kind = "numeric", unit_concept_id = 9529L)
```

    #> [1] 950002529706

The numeric encoding is concept × 1,000,000 + (unit modulo 1,000) ×
1,000 + analysis. A domain concept covariate instead uses concept ×
1,000 + analysis. Other families have category, range or hashed
coded-result identities. Use `omop_fe_id()` rather than inventing an ID
from a column name.

Some encodings can collide. The private calculation still selects the
declared full unit or concept/value pair; it never chooses a winner from
observed patients. Colliding declarations cannot share one reference
namespace. Keep the full reference records, not just the encoded number.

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

|                 | EstimatedMean | Nmissing | Nvalid | Ntotal |
| :-------------- | ------------: | -------: | -----: | -----: |
| studiesCombined |            80 |        0 |     36 |     36 |

The constructor names its column `fe_950002529706`, preserving its
declared identity. Keep those names by passing the variables as an
unnamed list. The mean baseline weight is 80 kg among the 36 first-visit
episodes. This result comes from the selected FeatureExtraction
definition; using a similar native variable name does not establish
semantic equivalence.

## Preserve the temporal namespace

``` r
temporal <- omop_feature_settings(list(temporal = TRUE, ConditionOccurrence = TRUE,
  temporalStartDays = c(-365L, -30L), temporalEndDays = c(-31L, -1L)))
history <- omop_fe_covariate(temporal, analysis_id = 101L,
  concept_id = 900201L, time_id = 2L)
omop_fe_references(list(history))$timeRef
```

| timeId | startDay | endDay | namespace               |
| -----: | -------: | -----: | :---------------------- |
|      1 |    \-365 |   \-31 | PrespecTemporalAnalyses |
|      2 |     \-30 |    \-1 | PrespecTemporalAnalyses |

The second interval is days −30 through −1, inclusive. Standard,
temporal, annual and sequence definitions have separate namespaces.
Sequence buckets use their declared date-part arithmetic, so they are
not interchangeable with fixed day windows. Annual mode supports its
declared domain-concept analyses; unsupported or inconsistent settings
refuse. Supplied SQL or R extractors are not executed by the settings
importer.

## Exchange time at risk without changing the day count

A pair of offsets is incomplete unless you also know its anchors,
inclusive or elapsed day convention, minimum duration and censoring
rules.

``` r
risk <- omop_import_time_at_risk(list(riskWindowStart = 1L, riskWindowEnd = 60L,
  startAnchor = "cohort start", endAnchor = "cohort start",
  maxDaysAtRisk = 30L, minDaysAtRisk = 1L, removeSubjectsWithPriorOutcome = FALSE), package = "CohortMethod")
risk[c("min_days", "max_days", "observation_anchor")]
```

    #> $min_days
    #> [1] 1
    #>
    #> $max_days
    #> [1] 31
    #>
    #> $observation_anchor
    #> [1] "index"

CohortMethod’s maximum caps the end at risk start + 30. Both ends are
inclusive, so this permits **31 days**, before observation or
next-window censoring. The imported native maximum retains those 31
days. Minimum duration is assessed on the full risk interval before an
outcome shortens follow-up. Import adds no death censoring unless
represented explicitly.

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

|                 | EstimatedMean | Nmissing | Nvalid | Ntotal |
| :-------------- | ------------: | -------: | -----: | -----: |
| studiesCombined |            31 |        0 |     36 |     36 |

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

``` r
omop_export_time_at_risk(risk, package = "CohortMethod")
```

    #> $removeSubjectsWithPriorOutcome
    #> [1] FALSE
    #>
    #> $priorOutcomeLookback
    #> [1] 99999
    #>
    #> $minDaysAtRisk
    #> [1] 1
    #>
    #> $maxDaysAtRisk
    #> [1] 30
    #>
    #> $riskWindowStart
    #> [1] 1
    #>
    #> $startAnchor
    #> [1] "cohort start"
    #>
    #> $riskWindowEnd
    #> [1] 60
    #>
    #> $endAnchor
    #> [1] "cohort start"
    #>
    #> $censorAtNewRiskWindow
    #> [1] FALSE

For IncidencePrevalence, `omop_import_time_at_risk(c(0, Inf), package =
"IncidencePrevalence")` describes inclusive, nonnegative target-entry
offsets capped at observation and cohort end. It exchanges the
denominator’s risk convention; eligibility, washouts, recurrent outcomes
and calendar incidence estimators still require their own definitions.
Reverse conversion refuses controls that cannot be represented exactly.

## Keep complete result identities

``` r
effects <- ds.omop.ohdsi.results("cm_result", type = "both", datasources = conns)
effects$per_site[[1]][c("database_id", "analysis_id", "target_comparator_id",
  "target_id", "comparator_id", "outcome_id", "log_rr", "se_log_rr")]
```

| database\_id | analysis\_id | target\_comparator\_id | target\_id | comparator\_id | outcome\_id | log\_rr | se\_log\_rr |
| :----------- | -----------: | ---------------------: | ---------: | -------------: | ----------: | ------: | ----------: |
| database\_1  |            1 |                      5 |          1 |              2 |          20 |     0.1 |         0.2 |

``` r
effects$meta$pooling_reason
```

    #> [1] "Physical study/database identities are retained per site; select matching estimates explicitly for synthesis."

The reader resolves the public target/comparator pair within the
authorised results schema. Only outcome 20 has sufficient arm/outcome
support and appears in this release. Outcome 21 is omitted; its absence
is not a zero effect. Projecting only `log_rr` would not bypass that
check. Negative upstream suppression sentinels become missing, never
zero.

These database-bearing effects are not automatically pooled. Match full
study keys and scientific definitions first. An analysis ID alone is not
unique across databases, comparisons or outcomes. Inline-arm
CohortMethod exports are also supported when they match a reviewed
layout; no database ID is invented when an older layout does not contain
one.

``` r
ds.omop.analysis.run("dsomop:hades.characterization.target_counts",
  datasources = conns)$per_site[[1]]
```

    #> Warning: analysis catalog: some entries depend on resources not present: tables
    #> {care_site, provider, condition_era, device_exposure, cost, drug_era, payer_plan_period,
    #> drug_strength, location}

| database\_id | characterization\_target\_id | setting\_id | n\_events | n\_people |
| :----------- | ---------------------------: | :---------- | --------: | --------: |
| database\_1  |                            1 | baseline    |        45 |        20 |

Here `database_id`, text `setting_id` and target identity travel with
the protected count. SCCS layouts retain database, analysis,
exposure-outcome set and coordinate identities. Schemas, unique keys and
reference completeness are checked before caller filters or limits. A
matching layout does not prove which upstream software produced the
data. The package source’s `interop/CONSUMERS.md` records supported
boundaries; the [calibration input
reference](https://isglobal-brge.github.io/dsOMOPClient/reference/omop_calibration_inputs.md)
describes the released-effect adapter used below.

## Declare negative controls as study assumptions

A negative-control outcome assumes a true relative risk of one, or log
relative risk zero. Selecting an outcome with a convenient observed
estimate does not justify that assumption. The following concepts are
teaching placeholders; a real protocol needs a scientifically justified
control set.

``` r
controls <- list(
  omop_negative_control(20L, concepts = 900201L, descendants = FALSE),
  omop_negative_control(21L, concepts = 900202L, descendants = FALSE))
inputs <- omop_calibration_inputs(effects, controls)
inputs[[1]]
```

| database\_id | target\_comparator\_id | analysis\_id | target\_id | comparator\_id | outcome\_id | log\_rr | se\_log\_rr | true\_log\_rr |
| :----------- | ---------------------: | -----------: | ---------: | -------------: | ----------: | ------: | ----------: | ------------: |
| database\_1  |                      5 |            1 |          1 |              2 |          20 |     0.1 |         0.2 |             0 |

This selects already-released effect rows and retains every database,
analysis, comparison and outcome key, adding `true_log_rr = 0`. Missing
estimates stay missing. It does not infer a null outcome from the
patients or fit calibration.

Alternatively, compute protected native estimates from the exposure
cohorts:

``` r
native <- ds.omop.negative_controls(controls, target_id = 1L, comparator_id = 2L,
  params = list(model_type = "poisson"), datasources = conns)
native
```

    #> <dsomop_result>
    #> Servers: site
    #> Type: split (per-server results)
    #>
    #> $site
    #>   analysis_id target_id comparator_id outcome_id log_rr se_log_rr true_log_rr
    #> 1           1         1             2         20     NA        NA           0
    #> 2           1         1             2         21     NA        NA           0
    #>
    #> Protection for outcome 20:
    #>   all servers: heuristic realised-contribution protection (reference calibration 0.1; no joint DP guarantee)
    #>   Estimand: per arm: persons, persons with a first outcome and time to first outcome or censoring in the observed window, capped at 3650 days for both events and time
    #>   Heuristic realised-contribution protection: discrete-Laplace noise (reference epsilon 0.1 split across the components) keyed on the people each component contains, so equivalent questions return the same answer. It is not a joint differential-privacy guarantee.
    #>
    #> Protection for outcome 21:
    #>   all servers: heuristic realised-contribution protection (reference calibration 0.1; no joint DP guarantee)
    #>   Estimand: per arm: persons, persons with a first outcome and time to first outcome or censoring in the observed window, capped at 3650 days for both events and time
    #>   Heuristic realised-contribution protection: discrete-Laplace noise (reference epsilon 0.1 split across the components) keyed on the people each component contains, so equivalent questions return the same answer. It is not a joint differential-privacy guarantee.

Protection is shown separately for each outcome and server. These are
the native effect route’s estimand and protection, not automatically
propensity-adjusted CohortMethod estimates. Equivalent outcome
definitions reuse their existing deterministic protection: the resolved
concept set and event domain identify an outcome, so duplicates and
order do not create new draws. Different outcome definitions have
different noise identities even when their realised outcomes happen to
be equal. An unavailable estimate stays in the result as missing;
another alias cannot recover it.

For downstream empirical calibration, choose finite compatible log
estimates and standard errors for one site, analysis and comparison,
then use `EmpiricalCalibration::fitNull()` and
`EmpiricalCalibration::calibrateP()` on the client. Multiple justified
controls are needed. The precomputed results supply only one finite
control estimate here, while both native estimates are unavailable.
These controls do not support a meaningful calibration exercise.
Protection changes uncertainty, and calibration does not undo that
change or guarantee coverage.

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
