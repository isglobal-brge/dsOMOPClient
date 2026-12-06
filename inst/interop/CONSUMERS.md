# OHDSI interchange consumers

These adapters preserve study declarations and the existing aggregate result
contracts. They do not execute supplied SQL/R, expose person covariates or model
coefficients, import a saved fitted model, or grant access to arbitrary result
tables. Physical tables must be in the connection's authorised results schema.

| Producer / layout | dsOMOP consumer | Downstream use | Identity and support |
| --- | --- | --- | --- |
| FeatureExtraction 3.14.0 prespecified or detailed settings object / JSON | `omop_feature_settings()`, `omop_fe_covariate()`; ordinary private recipe execution | Native modelling, protected recipe summaries; `omop_fe_references()` and the codebook supply `covariateRef`, `analysisRef`, `timeRef` declarations | Explicitly selected public IDs, settings namespace, temporal bucket/year; values stay private. Unsupported custom SQL/templates fail. |
| CohortMethod 6.0.3 `CreateStudyPopulationArgs` risk fields | `omop_import_time_at_risk()` / `omop_export_time_at_risk()` | `omop_time_at_risk_options()` for private survival outputs; export back to upstream settings | Independent anchors, inclusive endpoints, observation censoring, prior-outcome exclusion, min/max days and subsequent risk windows. |
| IncidencePrevalence 1.2.1 target-denominator `timeAtRisk` pairs | Same risk import/export APIs | Target-denominator windows and private survival outputs | Index offsets, observation/cohort-end caps, inclusive days. Population eligibility, washout and recurrent incidence estimation are separate analysis choices. |
| CohortMethod 5.2.0 / 5.3.0 aggregate `cm_result`, inline target/comparator IDs plus database ID | `ds.omop.ohdsi.results("cm_result")` | Per-site tables; `omop_calibration_inputs()` | `(database_id, analysis_id, target_id, comparator_id, outcome_id)`; both arm-person and outcome-event gates. |
| CohortMethod 6.0.3 aggregate `cm_result` plus `cm_target_comparator` | Same physical-results API | Same; public pair ID also retained | `(database_id, analysis_id, target_comparator_id, outcome_id)` and resolved arms. Complete unique reference and result keys checked before filters/projections/limits. Nesting remains represented by the pair ID. |
| Historical inline CM layout without database ID | Existing physical-results API | Per-site tables and explicitly contracted legacy pooling | Exact historical four-part study key. Upstream version stays unknown; database identity is never fabricated. |
| SCCS 6.1.5 aggregate `sccs_result` with database ID | `ds.omop.ohdsi.results("sccs_result")` | Per-site effect tables | Database, analysis, exposure-outcome set, covariate. Exposure-person and exposed/unexposed event supports remain private and gate all effect scalars together. |
| CohortGenerator 1.1.1 `cg_cohort_count`, `cg_cohort_count_neg_ctrl` | `ds.omop.analysis.run("hades.cohortgenerator.<table>")` | Protected count tables | Database and cohort IDs; same-row subject floor and small-cell suppression. |
| Characterization 4.1.0 `target_counts`, `case_counts`, `target_attrition`, `case_attrition` | `ds.omop.analysis.run("hades.characterization.<table>")` | Protected count/attrition tables | Database, text setting ID, target/case ID, case type or step. Small attrition losses coalesced within each complete study identity. |
| SCCS 6.1.5 `sccs_age_spanning`, `sccs_calendar_time_spanning`, `sccs_time_to_event` | `ds.omop.analysis.run("hades.selfcontrolledcaseseries.<table>")` | Protected person-support counts | Database, analysis, exposure-outcome set and coordinate keys. Unsupported event totals are omitted. |
| Declared negative-control concept sets or existing outcome cohorts | `omop_negative_control()`, `ds.omop.negative_controls()` | Client-side EmpiricalCalibration | One row per site/analysis/target/comparator/outcome, `log_rr`, `se_log_rr`, `true_log_rr=0`; protection metadata retained; unavailable estimates remain NA. |
| Definition-only HADES entries, CM propensity/model tables, private covariate exports, PLP model internals | Catalogue discovery only / existing private native workflows | No generic physical-results gateway | A table name or a published schema does not establish a safe release contract. |

FE covariates keep the declared full unit and concept/value identities when
upstream numeric or hash IDs collide. An observed-population collision winner
would let one person change other people's contributions, so it is not used.
Ambiguous containing observation periods yield private missing observation-time
values. Reference tables describe public declarations, not observed occurrences.

Current database-bearing CM/SCCS physical results are not automatically pooled:
align the complete study keys explicitly on the client. A matching structural
layout does not prove which package release produced a database; discovery
reports the layout and schema fingerprint while leaving `upstream_version`
unknown. Negative upstream count sentinels in the supported exports become
missing values before support checks, never zero. No calibrated scalar bypasses
the existing effect gate.

For empirical calibration, choose one site's compatible analysis and exposure
comparison. Retain the missing rows in the result and explicitly select usable
estimates for the calibration fit:

```r
x <- controls_result$per_site[["site"]]
usable <- is.finite(x$log_rr) & is.finite(x$se_log_rr) & x$se_log_rr > 0
null <- EmpiricalCalibration::fitNull(x$log_rr[usable], x$se_log_rr[usable])
# Calibrate a compatible released estimate on the client:
# EmpiricalCalibration::calibrateP(null, logRr, seLogRr)
```

The declaration of a negative control is the study author's assumption. These
adapters neither establish that assumption nor validate calibration coverage
after the protected estimator changes uncertainty. Native protected estimates
are not claimed to reproduce a propensity-adjusted CohortMethod study.

Pinned source definitions:

- [FeatureExtraction 3.14.0](https://github.com/OHDSI/FeatureExtraction/tree/53266f0233c2ee7cae127e8669ad35b0d60406ae)
- [CohortMethod 5.2.0 schema](https://github.com/OHDSI/CohortMethod/blob/d83c54356c5b122544ceb731fb7279fd6cf5e62c/inst/csv/resultsDataModelSpecification.csv)
- [CohortMethod 5.3.0 schema](https://github.com/OHDSI/CohortMethod/blob/5b70d20f15b1525ce45d9f69389a99753967b396/inst/csv/resultsDataModelSpecification.csv)
- [CohortMethod 6.0.3](https://github.com/OHDSI/CohortMethod/tree/dd1a2a856ef608547a99d3db2d60d5c872f80dc6)
- [IncidencePrevalence 1.2.1 source](https://github.com/darwin-eu/IncidencePrevalence/tree/1bbb79f5f1f61ed51da107e5edb061d0d852150f)
- [EmpiricalCalibration fitNull](https://ohdsi.github.io/EmpiricalCalibration/reference/fitNull.html)

Other physical result layouts retain their existing closed contracts; this
matrix does not declare every upstream table readable.
