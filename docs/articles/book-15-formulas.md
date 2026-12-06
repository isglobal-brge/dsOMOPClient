<div id="main" class="col-md-9" role="main">

# 15. Derived numeric formulas

<div class="learn-box">

**What you will learn**

Bind measurements at a common date, derive BMI, mean arterial pressure
and a ratio, and check the inputs needed for eGFR and duplicate
handling.

</div>

**You need:** the Opal login from [Getting
started](https://isglobal-brge.github.io/dsOMOPClient/articles/book-00-start.md)
and the recipe basics from [chapter
6](https://isglobal-brge.github.io/dsOMOPClient/articles/book-06-events.md).
Run the sections in order: each uses objects defined immediately above
it. This chapter uses `omop.synthea`, then
`omop.questionnaire_formulas`.

<div class="section level2">

## Find the inputs before calculating

Use the same Synthea resource as the lab chapter. A formula does not
make inputs comparable: check the measurement meaning, units and date
before combining them.

<div id="cb1" class="sourceCode">

``` r
library(dsOMOPClient)
conns <- ds.omop.login("https://localhost:8443", user = "administrator",
  password = "password", resource = "omop.synthea", server = "site")$conns
```

</div>

Search weight and height separately and inspect their standard status.
Select an exact name, not the first search hit.

<div id="cb2" class="sourceCode">

``` r
weight_hits <- ds.omop.concept.search("Body weight", domain = "Measurement", datasources = conns)$pooled
height_hits <- ds.omop.concept.search("Body height", domain = "Measurement", datasources = conns)$pooled
rbind(weight_hits, height_hits)[c("concept_id", "concept_name", "standard_concept", "vocabulary_id")]
weight_id <- weight_hits$concept_id[trimws(weight_hits$concept_name) == "Body weight"]
height_id <- height_hits$concept_id[trimws(height_hits$concept_name) == "Body height"]
body_sets <- list(weight = omop_concept_set(weight_id), height = omop_concept_set(height_id))
```

</div>

Body weight is **3025315** and Body height is **3036277**. Choosing the
exact name avoids mixing measurements with similar wording.

<div id="cb3" class="sourceCode">

``` r
weight_units <- ds.omop.value.counts("measurement", "unit_concept_id", concept_id = weight_id,
  type = "both", datasources = conns)$pooled
height_units <- ds.omop.value.counts("measurement", "unit_concept_id", concept_id = height_id,
  type = "both", datasources = conns)$pooled
weight_units[c("value", "concept_name", "n")]
height_units[c("value", "concept_name", "n")]
```

</div>

The inventories identify **9529**, kilogram, for weight and **8582**,
centimetre, for height. The `value` column holds the unit concept ID;
`n` is a record count released exactly after the small-cell checks.

</div>

<div class="section level2">

## Bind weight and height on the same day

Index on first weight. The exact-day tolerance selects both inputs at
that date. An absent height stays missing; choosing a distant height
silently would change the formula’s meaning. Synthea includes children,
so do not apply adult BMI bands.

<div id="cb4" class="sourceCode">

``` r
weight_event <- omop_event("measurement", body_sets$weight)
weight <- omop_value_at_index("measurement", body_sets$weight, tolerance = c(0, 0), unit = omop_unit(9529L))
height <- omop_value_at_index("measurement", body_sets$height, tolerance = c(0, 0), unit = omop_unit(8582L))
```

</div>

</div>

<div class="section level2">

## Declare a named BMI formula

The formula requires kilograms and metres. Declare the conversion from
each recorded unit into the physical unit the formula expects (called a
*coordinate* in the formula API). A factor of 0.01 converts centimetres
to metres; it is not a display-only rename.

<div id="cb5" class="sourceCode">

``` r
weight_kg <- omop_number(weight, omop_number_spec(unit =
  omop_number_unit("unit:9529", "coordinate:kg", factor = 1)))
height_m <- omop_number(height, omop_number_spec(unit =
  omop_number_unit("unit:8582", "coordinate:metres", factor = 0.01)))
bmi <- omop_formula_bmi(weight_kg, height_m)
body <- omop_study(weight_event, outputs = "baseline",
  baseline = list(weight = weight, height = height, bmi = bmi))
recipe_execute(body, out = c(baseline = "D_formula_body"), datasources = conns)
dsBaseClient::ds.summary("D_formula_body$bmi", datasources = conns)
```

</div>

The mean BMI is about 22.11 kg/m². BMI is kg divided by metres squared.
The formula uses the presented coordinates, requires positive finite
inputs and records its equation and definition in the codebook. Missing
or invalid inputs become missing privately. Same-day alignment remains a
study decision; a formula does not create it automatically.

**Exercise 1.** Round BMI to one decimal for presentation while keeping
the unrounded formula available.

Solution 1

<div id="cb6" class="sourceCode">

``` r
body_rounded <- omop_study(weight_event, outputs = "baseline",
  baseline = list(bmi = bmi, rounded = omop_number(bmi,
    omop_number_spec(rounding = omop_number_round("decimals", 1)))))
recipe_execute(body_rounded, out = c(baseline = "D_formula_rounded"), datasources = conns)
dsBaseClient::ds.summary("D_formula_rounded$rounded", datasources = conns)
```

</div>

The rounded BMI mean is about 22.1 kg/m². The final presentation
changes; the canonical BMI expression still uses its unrounded inputs.

</div>

<div class="section level2">

## Mean arterial pressure and a ratio

Find systolic and diastolic pressure, inspect their recorded units, then
bind both to the same systolic measurement date. The familiar
approximate MAP formula is (SBP + 2 × DBP) / 3; it is a derived
estimate, not a separately measured pressure.

<div id="cb7" class="sourceCode">

``` r
sbp_hits <- ds.omop.concept.search("Systolic blood pressure", domain = "Measurement", datasources = conns)$pooled
dbp_hits <- ds.omop.concept.search("Diastolic blood pressure", domain = "Measurement", datasources = conns)$pooled
rbind(sbp_hits, dbp_hits)[c("concept_id", "concept_name", "standard_concept", "vocabulary_id")]
```

</div>

Both pressure searches also return panel **40758413**, Blood pressure
systolic and diastolic. Select the separate systolic (**3004249**) and
diastolic (**3012888**) measurements for the formula.

<div id="cb8" class="sourceCode">

``` r
sbp_id <- sbp_hits$concept_id[trimws(sbp_hits$concept_name) == "Systolic blood pressure"]
dbp_id <- dbp_hits$concept_id[trimws(dbp_hits$concept_name) == "Diastolic blood pressure"]
pressure_units <- lapply(c(Systolic = sbp_id, Diastolic = dbp_id), function(id)
  ds.omop.value.counts("measurement", "unit_concept_id", concept_id = id,
    type = "both", datasources = conns)$pooled[c("value", "concept_name", "n")])
do.call(rbind, pressure_units)
```

</div>

Both pressures use **8876**, millimeter mercury (mmHg). Check both
inputs: a shared name for the result would not repair mismatched units.

<div id="cb9" class="sourceCode">

``` r
sbp_event <- omop_event("measurement", omop_concept_set(sbp_id))
sbp <- omop_value_at_index("measurement", sbp_id, tolerance = c(0, 0), unit = omop_unit(8876L))
dbp <- omop_value_at_index("measurement", dbp_id, tolerance = c(0, 0), unit = omop_unit(8876L))
sbp_mmhg <- omop_number(sbp, omop_number_spec(unit =
  omop_number_unit("unit:8876", "coordinate:mmHg", factor = 1)))
dbp_mmhg <- omop_number(dbp, omop_number_spec(unit =
  omop_number_unit("unit:8876", "coordinate:mmHg", factor = 1)))
map <- omop_formula_map(sbp_mmhg, dbp_mmhg)
ratio <- omop_formula_ratio(sbp_mmhg, dbp_mmhg, unit = "1")
pressure <- omop_study(sbp_event, outputs = "baseline", baseline = list(map = map, ratio = ratio))
recipe_execute(pressure, out = c(baseline = "D_formula_pressure"), datasources = conns)
dsBaseClient::ds.summary("D_formula_pressure$map", datasources = conns)
```

</div>

The MAP summary describes the same-day formula, in mmHg; its mean is
about 93.54. This is an approximation from two pressure readings.

**Exercise 2.** Summarise the dimensionless systolic/diastolic ratio. Is
its unit mmHg?

Solution 2

<div id="cb10" class="sourceCode">

``` r
dsBaseClient::ds.summary("D_formula_pressure$ratio", datasources = conns)
```

</div>

The mean ratio is about 1.5. Its unit is not mmHg: the identical
numerator and denominator units cancel. That does not make ratios from
different measurement definitions interchangeable.

</div>

<div class="section level2">

## eGFR: validate the prerequisites before deriving

The race-free adult CKD-EPI 2021 creatinine equation needs serum
creatinine, age and sex. Its public formula is 142 × min(Scr/κ, 1)^α ×
max(Scr/κ, 1)^−1.2 × 0.9938^age, with κ = 0.7 and α = −0.241 for female,
κ = 0.9 and α = −0.302 for male, and a further factor 1.012 for female.
Scr is in mg/dL. See the [National Kidney Foundation
equation](https://www.kidney.org/ckd-epi-creatinine-equation-2021).

Do not use urine measurements in place of serum measurements just to
obtain a released result. This check distinguishes vocabulary
availability from observed use:

<div id="cb11" class="sourceCode">

``` r
creatinine_hits <- ds.omop.concept.search("Creatinine", domain = "Measurement",
  vocabulary = "LOINC", datasources = conns)$pooled
creatinine_hits[c("concept_id", "concept_name", "standard_concept")]
serum_id <- creatinine_hits$concept_id[trimws(creatinine_hits$concept_name) ==
  "Creatinine [Mass/volume] in Serum or Plasma"]
serum_set <- omop_concept_set(serum_id)
serum_locations <- ds.omop.concept.locate(serum_id, type = "both", datasources = conns)
serum_locations$per_site[[1]]
```

</div>

The serum locator returns no releasable row. An empty locator result can
mean no records or too few people to release; it does not establish
absence. The public synthetic source has 12 serum/plasma creatinine
records from one person, which is below the release threshold. Blood
creatinine is a different specimen, and the first search hit is a urine
microalbumin/creatinine ratio, a different analyte. Neither is a
substitute for suitable serum measurements.

The formula requires standardized serum creatinine in mg/dL, completed
age at measurement, and an explicit mapping to the equation’s
female/male branches. It returns missing for children, nonpositive
creatinine and unmapped sex. Save the intended serum definition in a
named project file before moving to the separate questionnaire example.
Saving lets later work reuse exactly the same concept definitions.

<div id="cb12" class="sourceCode">

``` r
formula_file <- "formula-concepts.rds"
formula_concepts <- list(body = body_sets, systolic = omop_concept_set(sbp_id),
  diastolic = omop_concept_set(dbp_id), serum_creatinine = serum_set)
saveRDS(formula_concepts, formula_file)
```

</div>

</div>

<div class="section level2">

## Collapse repeated episodes deliberately

With `select = "all"`, every eligible weight reading starts a population
episode. A person can therefore have several episodes. Requesting person
grain requires an explicit collapse rule: first_episode, last_episode or
any. This collapses repeated population episodes, not duplicate source
measurements.

<div id="cb13" class="sourceCode">

``` r
episodes <- omop_population("weights", index = omop_index(weight_event, select = "all"))
collapsed <- omop_recipe(populations = list(episodes), variables = list(weight = weight),
  outputs = omop_output("people", rows = "weights", format = "wide", grain = "person",
    collapse = "first_episode"))
recipe_execute(collapsed, out = c(people = "D_collapsed_weights"), datasources = conns)
dsBaseClient::ds.summary("D_collapsed_weights$weight", datasources = conns)
```

</div>

The first-episode weight mean is 50.45 kg. Selecting the closest reading
chooses one reading; averaging combines all eligible readings. A
same-day window alone does not decide how duplicates are combined.
Document whether the problem is repeated episodes or duplicated source
records before choosing a collapse or reducer. The events chapter
compares record counts with distinct-day counts.

Compare the last eligible episode with the first one.

<div id="cb14" class="sourceCode">

``` r
last_episode <- omop_recipe(populations = list(episodes), variables = list(weight = weight),
  outputs = omop_output("people", rows = "weights", format = "wide", grain = "person",
    collapse = "last_episode"))
recipe_execute(last_episode, out = c(people = "D_last_weights"), datasources = conns)
dsBaseClient::ds.summary("D_last_weights$weight", datasources = conns)
```

</div>

The last-episode weight mean is 66.60 kg, compared with 50.45 kg at the
first episode. The Synthea population includes children growing across
years, which helps explain this large difference. Each person
contributes their selected episode; this is not an average over all
measurements or episodes.

</div>

<div class="section level2">

## Execute eGFR with declared synthetic inputs

`omop.questionnaire_formulas` holds synthetic standardized serum
creatinine measurements and explicitly named equation-sex categories.
This is formula practice, separate from the Synthea data. Its partial
birth dates remain incomplete so that missing age still produces missing
eGFR.

<div id="cb15" class="sourceCode">

``` r
ds.omop.disconnect(datasources = conns)
ds.omop.connect(resource = "omop.questionnaire_formulas", datasources = conns)
```

</div>

<div id="cb16" class="sourceCode">

``` r
formula_hits <- ds.omop.concept.search("Teaching standardized serum creatinine",
  domain = "Measurement", datasources = conns)$pooled
sex_hits <- ds.omop.concept.search(NULL, domain = "Gender", datasources = conns)$pooled
rbind(formula_hits, sex_hits)[c("concept_id", "concept_name", "standard_concept", "vocabulary_id")]
formula_id <- formula_hits$concept_id
formula_set <- omop_concept_set(formula_id)

ds.omop.value.counts("measurement", "unit_concept_id", concept_id = formula_id,
  type = "both", datasources = conns)$pooled[c("value", "concept_name", "n")]
sex_ids <- setNames(sex_hits$concept_id, sex_hits$concept_name)
formula_concepts$questionnaire <- list(creatinine = formula_set, sex = sex_ids)
saveRDS(formula_concepts, formula_file)
```

</div>

Creatinine **970001** is a local teaching concept with no external
mappings. The equation branches use Female **8532** and Male **8507**.
The synthetic source explicitly defines standardized serum measurements
in mg/dL. The clinical equivalents would require assay and source
validation. With `missing = "keep"`, the first selected missing reading
stays missing rather than being skipped. With `scope = "episode"`, the
age anchor is selected within the current episode.

<div id="cb17" class="sourceCode">

``` r
serum_event <- omop_event("measurement", formula_set, unit = omop_unit(8840L))
creatinine <- omop_variable(event = serum_event,
  reducer = omop_reduce("first_value", missing = "keep"))
creatinine <- omop_number(creatinine, omop_number_spec(unit =
  omop_number_unit("unit:8840", "coordinate:idms_creatinine_mg_dl", factor = 1)))
egfr <- omop_formula_egfr_ckdepi2021(creatinine,
  age = omop_age_at(omop_anchor(serum_event, which = "first", scope = "episode")),
  sex = omop_variable(table = "person", column = "gender_concept_id"),
  sex_map = list(female = paste0("concept:", sex_ids[["FEMALE"]]),
    male = paste0("concept:", sex_ids[["MALE"]])))
egfr_recipe <- omop_recipe(
  populations = omop_population("measurements", index = omop_index(serum_event)),
  variables = list(egfr = egfr),
  outputs = omop_output("people", rows = "measurements", format = "wide"))
egfr_result <- recipe_execute(egfr_recipe, out = "D_egfr", datasources = conns)
dsBaseClient::ds.summary("D_egfr$egfr", datasources = conns)
dsBaseClient::ds.numNA("D_egfr$egfr", datasources = conns)
```

</div>

Mean eGFR is 86.12 mL/min/1.73 m². There are 36 valid estimates and 12
missing because of incomplete birth dates. The output is an adult
estimate in mL/min/1.73 m². Age is completed calendar years at the
selected creatinine measurement. Missing age or an unmapped equation-sex
category remains missing; the formula never guesses a branch or adds a
race term.

**Exercise 3.** Inspect the formula and its unit retained with the
table.

Solution: retain the equation and its eligibility rules

<div id="cb18" class="sourceCode">

``` r
formula_record <- recipe_codebook(egfr_result)[[1]]$formulas[[1]]
formula_record[c("equation", "unit")]
```

</div>

The equation and unit identify what was calculated. Keep the full
formula record with the saved codebook, including its adult eligibility
rules.

</div>

<div class="section level2">

## Collapse duplicate readings within a day

The questionnaire weights use concept **950002**, Body weight
(questionnaire), and unit **9529**, kilogram. With the formula data, 12
people have weights 60 and 72 kg on the same day, then 66 kg two days
later. For them, daily mean then mean is 66 kg; daily max then mean is
69 kg. The other measured groups have values 80 and 100 kg, and 12
people have no weight. Synthea weights have no same-day duplicates, so
they cannot demonstrate this difference.

<div id="cb19" class="sourceCode">

``` r
weight_info <- ds.omop.concept.lookup(c(950002L, 9529L), datasources = conns)$pooled
weight_info[c("concept_id", "concept_name")]
```

</div>

The lookup confirms the questionnaire weight and kilogram IDs used
below.

<div id="cb20" class="sourceCode">

``` r
rows <- omop_number_rows(omop_event("measurement", 950002L, unit = omop_unit(9529L)))
daily <- omop_recipe(variables = list(
  daily_mean = omop_number_daily(rows, reducer = omop_reduce("mean"), within_day = "mean"),
  daily_max = omop_number_daily(rows, reducer = omop_reduce("mean"), within_day = "max")))
recipe_execute(daily, out = "D_daily", datasources = conns)
dsBaseClient::ds.mean("D_daily$daily_mean", datasources = conns)$Mean.by.Study
dsBaseClient::ds.mean("D_daily$daily_max", datasources = conns)$Mean.by.Study
```

</div>

The overall means are **82 and 83 kg**, each based on 36 people, with 12
missing. Only the first group’s values change. Each observed day
contributes once after within-day reduction; absent days are not filled.
Choose the rule for the study question, because repeated readings can
otherwise give a day extra weight.

</div>

<div class="section level2">

## Recap

Align meanings, units and dates before arithmetic. Named formulas
preserve private inputs and declared units; missing prerequisites are a
reason to stop a formula study. Choose a collapse rule for repeated
population episodes and a separate within-day rule for duplicate
readings.

**Next:** [16. Longitudinal data: from events to
analysis](https://isglobal-brge.github.io/dsOMOPClient/articles/book-16-longitudinal.md).

</div>

</div>
