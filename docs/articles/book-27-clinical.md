# 27\. Scores and clinical formulas

**What you will learn**

Align formula inputs, declare physical units, preserve invalid or
missing results, and distinguish a condition-history score from an
adjudicated score.

**You need:** an existing localhost Opal login,
`omop.questionnaire_clinical` attached, and `conns`. This teaching
resource extends the questionnaire with same-day lipid measurements,
coded conditions and adjudicated score components. The following IDs are
local teaching concepts, not portable clinical definitions.

## Define the assessment and align its inputs

The assessment is the first total-cholesterol measurement, concept
**980001**. HDL is **980002** and triglycerides are **980003**. All
three are recorded in mg/dL, unit **8840**, on the same day. Choose a
day-zero window so that a remote measurement cannot silently supply an
input.

``` r
assessment <- omop_event("measurement", 980001L, unit = omop_unit(8840L))
total <- omop_value_at_index("measurement", 980001L,
  tolerance = c(0, 0), unit = omop_unit(8840L))
hdl <- omop_value_at_index("measurement", 980002L,
  tolerance = c(0, 0), unit = omop_unit(8840L))
triglycerides <- omop_value_at_index("measurement", 980003L,
  tolerance = c(0, 0), unit = omop_unit(8840L))
```

The constructor needs physical coordinates, as in
[chapter 15](https://isglobal-brge.github.io/dsOMOPClient/articles/book-15-formulas.md).
A conversion factor of one declares that the selected OMOP unit already
matches the formula’s mg/dL coordinate.

``` r
lipid_units <- omop_number_spec(unit =
  omop_number_unit("unit:8840", "coordinate:mg_dl", factor = 1))
total_mg_dl <- omop_number(total, lipid_units)
hdl_mg_dl <- omop_number(hdl, lipid_units)
tg_mg_dl <- omop_number(triglycerides, lipid_units)
ldl <- omop_formula_ldl_friedewald(total_mg_dl, hdl_mg_dl, tg_mg_dl)
```

This estimate is total cholesterol minus HDL minus triglycerides/5 in
mg/dL. The mmol/L form uses triglycerides/2.2. The constructor requires
matching coordinates; writing a unit label cannot convert a measurement.

## Predict valid and missing results

All 48 people have total cholesterol 200 and HDL 50. Four groups of
twelve have triglycerides 150, 200, 400 or missing. Expect LDL 120, 110,
missing and missing: the equation excludes triglycerides at or above 400
mg/dL. A missing input is not zero. Negative estimates also become
missing.

``` r
lipids <- omop_study(assessment, outputs = "baseline", baseline = list(ldl = ldl))
recipe_execute(lipids, out = c(baseline = "D_lipids"), datasources = conns)
dsBaseClient::ds.mean("D_lipids$ldl", type = "combine", datasources = conns)$Global.Mean
```

|                 | EstimatedMean | Nmissing | Nvalid | Ntotal |
| :-------------- | ------------: | -------: | -----: | -----: |
| studiesCombined |           115 |       24 |     24 |     48 |

``` r
dsBaseClient::ds.numNA("D_lipids$ldl", datasources = conns)
```

    #> $site
    #> [1] 24

The mean is 115 mg/dL among the 24 valid estimates; 24 are missing.
Averaging after replacing missing estimates by zero would answer a
different question. The study must establish assay comparability and the
clinical suitability of the equation. Passing its arithmetic checks
alone does not establish those.

## Choose the formula and its assumptions

The same selection → coordinate → formula → private output pattern
applies to the other clinical constructors. This table names their
required inputs so you can choose the appropriate definition before
building a recipe.

| Constructor                                                           | Inputs and choice                                                                                 | Interpretation or missingness                                                                                                 |
| --------------------------------------------------------------------- | ------------------------------------------------------------------------------------------------- | ----------------------------------------------------------------------------------------------------------------------------- |
| `omop_formula_qtc(qt, rr, method)`                                    | QT and RR in `coordinate:seconds` or `coordinate:milliseconds`; `bazett` or `fridericia`          | Output keeps QT’s unit; nonpositive RR is missing. Both intervals must describe the same assessment.                          |
| `omop_formula_bsa(weight, height, method)`                            | `coordinate:kg` and `coordinate:cm` or `coordinate:metres`; `mosteller` or `dubois`               | Output is m²; nonpositive inputs are missing.                                                                                 |
| `omop_formula_corrected_calcium(calcium, albumin)`                    | mg/dL with g/dL, or mmol/L with g/L coordinates                                                   | Conventional albumin-adjusted estimate, not measured ionized calcium.                                                         |
| `omop_formula_anion_gap(sodium, chloride, bicarbonate, potassium)`    | Matching mmol/L or mEq/L coordinates; potassium is optional                                       | Omitting potassium changes the equation. Negative gaps remain valid values.                                                   |
| `omop_formula_hba1c_category(hba1c)`                                  | `coordinate:hba1c_percent` or `coordinate:hba1c_mmol_mol`                                         | Ordered nonpregnant reference ranges; exact boundaries enter the higher category. A range alone does not establish diagnosis. |
| `omop_formula_anaemia_who(haemoglobin, age, sex, sex_map, pregnancy)` | Hb in g/L or g/dL; completed months at that Hb measurement; explicit sex map and pregnancy status | Category, threshold or difference from threshold; unsupported ages or required unknown inputs give missing.                   |

For anaemia, select Hb with `missing = "keep"` and align age to that
same first/last/nth record, or select Hb on index day and use age at
index. `pregnancy = "not_pregnant"` asserts that the study excludes
pregnancy; it is not a way to fill unknown status. Numeric pregnancy
inputs are 0 for known nonpregnancy and 1/2/3 for known trimester.
Smoking or altitude adjustments are not inferred. See the [formula
reference](https://isglobal-brge.github.io/dsOMOPClient/reference/omop_formula_ldl_friedewald.md)
for the exact equations, reference boundaries and supported age domains.

## A score from condition history

An Elixhauser score can be declared directly. The teaching vocabulary
maps three condition categories, giving four groups scores −4, 11, −3
and 0 at the assessment date.

``` r
comorbidity <- omop_study(assessment, outputs = "baseline",
  baseline = list(elixhauser = omop_score("elixhauser")))
recipe_execute(comorbidity, out = c(baseline = "D_comorbidity"), datasources = conns)
dsBaseClient::ds.mean("D_comorbidity$elixhauser", type = "combine",
  datasources = conns)$Global.Mean
```

|                 | EstimatedMean | Nmissing | Nvalid | Ntotal |
| :-------------- | ------------: | -------: | -----: | -----: |
| studiesCombined |             1 |        0 |     48 |     48 |

The mean is 1. Negative weights are retained. The score uses condition
history on or before the index, with mapped ICD10/ICD10CM categories and
descendants. An available empty history scores zero. No mapping
vocabulary refuses; an incomplete mapping can miss categories. This
condition-history adaptation does not implement inpatient
present-on-admission or diagnosis-related-group exclusions. Other
`omop_score()` choices include `charlson`, `chads2`, `chadsvasc`, `dcsi`
and `hfrs`; inspect each definition before substituting it.

## A score from explicit clinical components

HAS-BLED needs nine assessed binary components. Diagnosis presence alone
cannot establish uncontrolled pressure, labile INR, current drug use or
alcohol use. Here the resource already holds adjudicated 0/1/missing
numeric observations **981001–981009**, in the order shown below, on the
assessment day. Their declared dimensionless unit is the local teaching
unit **989001**.

Use the same reducer for each component. `missing = "keep"` prevents a
missing selected answer from being replaced by an earlier one. The unit
is dimensionless.

``` r
at_assessment <- omop_reduce("last_value", value = "value_as_number",
  missing = "keep", window = omop_window(0, 0))
binary_units <- omop_number_spec(unit = omop_number_unit("unit:989001", "1", factor = 1))
```

``` r
components <- list(
  hypertension = omop_number(omop_variable(event = omop_event("observation", 981001L, unit = omop_unit(989001L)),
    reducer = at_assessment), binary_units),
  renal = omop_number(omop_variable(event = omop_event("observation", 981002L, unit = omop_unit(989001L)),
    reducer = at_assessment), binary_units),
  liver = omop_number(omop_variable(event = omop_event("observation", 981003L, unit = omop_unit(989001L)),
    reducer = at_assessment), binary_units),
  stroke = omop_number(omop_variable(event = omop_event("observation", 981004L, unit = omop_unit(989001L)),
    reducer = at_assessment), binary_units),
  bleeding = omop_number(omop_variable(event = omop_event("observation", 981005L, unit = omop_unit(989001L)),
    reducer = at_assessment), binary_units),
  labile_inr = omop_number(omop_variable(event = omop_event("observation", 981006L, unit = omop_unit(989001L)),
    reducer = at_assessment), binary_units),
  elderly = omop_number(omop_variable(event = omop_event("observation", 981007L, unit = omop_unit(989001L)),
    reducer = at_assessment), binary_units),
  drugs = omop_number(omop_variable(event = omop_event("observation", 981008L, unit = omop_unit(989001L)),
    reducer = at_assessment), binary_units),
  alcohol = omop_number(omop_variable(event = omop_event("observation", 981009L, unit = omop_unit(989001L)),
    reducer = at_assessment), binary_units))
bled <- omop_has_bled(components)
```

All nine names are required. During execution, the server checks private
component values: missing or nonbinary inputs produce a missing total,
not a smaller score. The source’s adjudication criteria and assessment
date belong in the protocol.

``` r
bleeding <- omop_study(assessment, outputs = "baseline", baseline = list(has_bled = bled))
recipe_execute(bleeding, out = c(baseline = "D_bleeding"), datasources = conns)
dsBaseClient::ds.mean("D_bleeding$has_bled", type = "combine",
  datasources = conns)$Global.Mean
```

|                 | EstimatedMean | Nmissing | Nvalid | Ntotal |
| :-------------- | ------------: | -------: | -----: | -----: |
| studiesCombined |      2.666667 |       12 |     36 |     48 |

``` r
dsBaseClient::ds.numNA("D_bleeding$has_bled", datasources = conns)
```

    #> $site
    #> [1] 12

Two components are present for everyone; renal status is 1, 0, missing
and 1 in the four groups. The valid totals are 3, 2 and 3, with mean
8/3, and twelve totals remain missing. `omop_score("has_bled",
components = components)` is an equivalent declaration.

## Exercise: retain the equation’s provenance

Which record should accompany the assigned LDL column?

Solution

``` r
recipe_codebook(lipids)[[1]]$columns[c("name", "semantic_type", "r_type")]
```

| name            | semantic\_type | r\_type   |
| :-------------- | :------------- | :-------- |
| row\_id         | key            | character |
| cohort\_row\_id | key            | character |
| person\_id      | key            | character |
| ldl             | numeric        | double    |

``` r
recipe_save(lipids, "lipid-definition.json")
```

The codebook describes the output types. The saved recipe retains the
formula, unit conversions, selections and provenance; the full codebook
also contains its method declaration. Neither artifact proves
contemporaneous source data: that meaning comes from the explicit
day-zero selections.

**Next:** [28. Timed kidney injury and growth
scores](https://isglobal-brge.github.io/dsOMOPClient/articles/book-28-timed-clinical.md).
