<div id="main" class="col-md-9" role="main">

# 28. Timed kidney injury and growth scores

<div class="learn-box">

**What you will learn**

Keep the history needed for creatinine-based AKI, distinguish timestamps
from dates, and align a child’s age, sex and measurement for a WHO
growth score.

</div>

**You need:** an existing localhost Opal login with
`omop.questionnaire_clinical` and `conns`. Later we switch the attached
resource to `omop.questionnaire_growth`. Both contain synthetic teaching
measurements.

<div class="section level2">

## Keep serial creatinine as event rows

Concept **970001** is the teaching serum creatinine, in mg/dL
(**8840**). Unlike a single-value formula, AKI needs each sample and its
earlier baselines. Do not take the maximum creatinine before asking for
the stages.

<div id="cb1" class="sourceCode">

``` r
creatinine_event <- omop_event("measurement", 970001L, unit = omop_unit(8840L))
creatinine <- omop_number(omop_number_rows(creatinine_event),
  omop_number_spec(unit = omop_number_unit("unit:8840",
    "coordinate:creatinine_mg_dl", factor = 1)))
aki <- omop_kdigo_aki(creatinine, reducer = omop_reduce("max"),
  time_precision = "datetime")
```

</div>

The server stages each sample against strictly earlier samples, then
takes the maximum stage. Its creatinine rules use a rise of at least 0.3
mg/dL in 48 hours or a ratio of at least 1.5 in seven days. The earlier
**minimum** within each lookback is the baseline. Ratio thresholds 2 and
3 give stages 2 and 3; an absolute value of at least 4 mg/dL gives stage
3 only after an acute criterion.

This is the creatinine branch of KDIGO. It does not infer urine output,
renal replacement therapy or a paediatric eGFR branch. Zero means no
qualifying rise in the observed samples; no prior sample gives missing,
not stage zero.

</div>

<div class="section level2">

## Publish a maximum stage and request its distribution

The resource has two measurements exactly 48 hours apart. Everyone
starts at 1 mg/dL; groups of twelve finish at 1, 1.3, 2 or 3. Expect
maximum stages 0, 1, 2 and 3. The second sample at exactly 48 hours is
included.

<div id="cb2" class="sourceCode">

``` r
kidney <- omop_recipe(variables = list(aki = aki),
  outputs = omop_output("kidney", format = "wide", grain = "person"))
recipe_execute(kidney, out = c(kidney = "D_kidney"), datasources = conns)
dsBaseClient::ds.table("D_kidney$aki", datasources = conns)$output.list$TABLES.COMBINED_all.sources_counts
```

</div>

The stages have twelve people each. Those counts passed the tabulation
check; the individual stages and sample timestamps remain on the server.

`time_precision = "datetime"` requires real timestamps consistent with
the CDM dates. `time_precision = "date"` explicitly approximates each
date as midnight. Two calendar dates cannot establish an exact elapsed
48-hour interval. Use that approximation only when the protocol permits
it.

</div>

<div class="section level2">

## Restrict assessment without discarding the baseline

To assess only the entry day, put the window on the stage reducer. Keep
the creatinine event broad enough to retain earlier baseline samples.

<div id="cb3" class="sourceCode">

``` r
assessment <- omop_population("assessment", index = omop_index(creatinine_event,
  select = "last"))
entry_stage <- omop_kdigo_aki(creatinine,
  reducer = omop_reduce("max", window = omop_window(0, 0)))
at_entry <- omop_recipe(populations = list(assessment),
  variables = list(aki = entry_stage),
  outputs = omop_output("assessment", rows = "assessment"))
recipe_execute(at_entry, out = c(assessment = "D_entry_aki"), datasources = conns)
dsBaseClient::ds.table("D_entry_aki$aki", datasources = conns)$output.list$TABLES.COMBINED_all.sources_counts
```

</div>

The stages agree here because the last sample is each person’s maximum
stage. Filtering the source event to index day would remove the baseline
and change the answer. Samples at the same timestamp do not count as
earlier baselines.

</div>

<div class="section level2">

## Switch to the children’s assessment resource

The growth resource has 48 children, all assessed at age 731 days. The
local measurement **980004** is recumbent length, in centimetres
(**8582**). Four groups have lengths 82, 86.55, 90 and 150 cm. The last
group illustrates an implausibility flag; it is deliberately not
corrected during analysis.

<div id="cb4" class="sourceCode">

``` r
ds.omop.disconnect(datasources = conns)
ds.omop.connect(resource = "omop.questionnaire_growth", datasources = conns)
```

</div>

<div id="cb5" class="sourceCode">

``` r
length_event <- omop_event("measurement", 980004L, unit = omop_unit(8582L))
length_value <- omop_variable(event = length_event,
  reducer = omop_reduce("last_value", missing = "keep"))
length_cm <- omop_number(length_value, omop_number_spec(unit =
  omop_number_unit("unit:8582", "coordinate:cm", factor = 1)))
age_days <- omop_age_at(omop_anchor(length_event, which = "last"), unit = "days")
sex <- omop_variable(table = "person", column = "gender_concept_id")
sex_map <- list(male = "concept:8507", female = "concept:8532")
```

</div>

Age belongs to the selected measurement date, not today’s date. The sex
map uses stable concept identities rather than factor positions.
`measure = "length"` records the measurement position; it is not an
output label.

<div id="cb6" class="sourceCode">

``` r
z <- omop_growth_zscore("height_for_age", age_days, sex, height = length_cm,
  sex_map = sex_map, reference = "who2006", measure = "length")
flag <- omop_growth_zscore("height_for_age", age_days, sex, height = length_cm,
  sex_map = sex_map, reference = "who2006", measure = "length", output = "flag")
growth <- omop_recipe(variables = list(height_z = z, height_flag = flag),
  outputs = omop_output("growth", format = "wide", grain = "person"))
recipe_execute(growth, out = c(growth = "D_growth"), datasources = conns)
dsBaseClient::ds.table("D_growth$height_flag", datasources = conns)$output.list$TABLES.COMBINED_all.sources_counts
```

</div>

Twelve measurements are flagged. A flagged z-score remains a private
value; the flag does not automatically delete it. Request the companion
flag, decide the study’s exclusion policy, and retain that decision in
the recipe or record. Unknown sex or unsupported ages produce missing
values and flags.

</div>

<div class="section level2">

## Select the reference deliberately

| Reference | Supported age domain                                         | Indicators                                                                      |
|-----------|--------------------------------------------------------------|---------------------------------------------------------------------------------|
| `who2006` | Below 60 months, with age in days by default                 | Height/length-for-age, weight-for-age, weight-for-height/length and BMI-for-age |
| `who2007` | From 60 to below 229 months; weight-for-age below 121 months | Height-for-age, weight-for-age and BMI-for-age                                  |

There is no automatic switch or extrapolation between references. Months
convert using 30.4375 days when required. For weight indicators, supply
aligned kg measurements; omitted oedema explicitly assumes no oedema.
Present or unknown oedema invalidates weight indicators. An event
expression with scalar operands also needs explicit broadcasting.

The server calls the WHO packages’ exported calculations. The
reference’s length/height adjustments and rounding apply; at this age
recumbent length is adjusted to standing height. Height-for-age flags
values outside −6 to 6; other indicators have their own limits.
`output = "position_flag"` separately checks standing height below nine
months under `who2006`.

</div>

<div class="section level2">

## Exercise: reject an undefined reference

Can you request weight-for-height with `who2007`?

Solution

No. That reference has no weight-for-height definition. Choose an
indicator defined for the child’s age and required measurements; do not
relabel a score from another reference. A missing or refused score is
not a z-score of zero.

**Next:** [29. Medicines, pregnancy episodes and
attrition](https://isglobal-brge.github.io/dsOMOPClient/articles/book-29-derived-studies.md).

</div>

</div>
