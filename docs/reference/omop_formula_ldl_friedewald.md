<div id="main" class="col-md-9" role="main">

# Clinical formulas and reference categories as private numeric declarations

<div class="ref-description section level2">

These versioned constructors expand into existing numeric operations.
All patient computation stays on the server and final releases use the
existing release gate. Inputs bind at their presented stage, preserving
explicit unit conversions. Sources and selection windows must be aligned
by the protocol.

</div>

<div class="section level2">

## Usage

<div class="sourceCode">

``` r
omop_formula_ldl_friedewald(
  total_cholesterol,
  hdl,
  triglycerides,
  version = "1.0.0"
)

omop_formula_qtc(qt, rr, method = c("bazett", "fridericia"), version = "1.0.0")

omop_formula_bsa(
  weight,
  height,
  method = c("mosteller", "dubois"),
  version = "1.0.0"
)

omop_formula_corrected_calcium(calcium, albumin, version = "1.0.0")

omop_formula_anion_gap(
  sodium,
  chloride,
  bicarbonate,
  potassium = NULL,
  version = "1.0.0"
)

omop_formula_hba1c_category(hba1c, version = "1.0.0")

omop_formula_anaemia_who(
  haemoglobin,
  age,
  sex,
  sex_map,
  pregnancy = NULL,
  result = c("category", "threshold", "difference"),
  version = "1.0.0"
)
```

</div>

</div>

<div class="section level2">

## Arguments

-   total_cholesterol, hdl, triglycerides:

    Selected lipid variables in matching coordinate:mg_dl or
    coordinate:mmol_l.

-   version:

    Installed exact formula version, currently 1.0.0.

-   qt, rr:

    QT and RR intervals in coordinate:milliseconds or
    coordinate:seconds. QTc retains the QT coordinate.

-   method:

    QTc: bazett or fridericia. BSA: mosteller or dubois.

-   weight, height:

    Weight in coordinate:kg; height in coordinate:cm or
    coordinate:metres.

-   calcium, albumin:

    Total calcium and albumin: respectively coordinate:mg_dl and
    coordinate:g_dl, or coordinate:mmol_l and coordinate:g_l.

-   sodium, chloride, bicarbonate, potassium:

    Selected electrolyte variables in matching coordinate:mmol_l or
    coordinate:meq_l. NULL potassium omits it.

-   hba1c:

    HbA1c in coordinate:hba1c_percent (NGSP/DCCT) or
    coordinate:hba1c_mmol_mol (IFCC).

-   haemoglobin:

    Selected haemoglobin in coordinate:g_l or coordinate:g_dl.

-   age:

    Completed calendar months from omop_age_at at the selected
    haemoglobin observation, using a first/last/nth selector with
    missing=keep, or age at index with a day-zero haemoglobin selection.

-   sex:

    Categorical variable explicitly mapped to equation sex by the study.

-   sex_map:

    Named list female and male containing disjoint known category
    identities, as for omop_formula_egfr_ckdepi2021.

-   pregnancy:

    Numeric variable in unit 1: 0 = known not pregnant, 1/2/3 = known
    trimester. NULL means unknown; the public string "not_pregnant"
    asserts the study excludes pregnancy. Unknown/invalid values produce
    NA for females aged 12 or older. Sex and pregnancy must refer to the
    haemoglobin anchor.

-   result:

    Anaemia result: category (ordered anaemia/not_anaemia), threshold
    (g/L), or difference (haemoglobin minus threshold, g/L).

</div>

<div class="section level2">

## Value

An ordinary numeric or ordered-category variable with immutable formula
provenance. Apply omop_number to numeric results for conversions,
rounding, bins and categories; use ordinary numeric dependencies for
further formulas.

</div>

<div class="section level2">

## Details

Friedewald uses TG/5 in mg/dL and TG/2.2 in mmol/L, strictly below TG
400 mg/dL or 4.5 mmol/L. The study must establish fasting suitability
and absence of chylomicronaemia. Negative LDL estimates become NA. QTc
uses the square root (Bazett) or cube root (Fridericia) of RR in
seconds. Mosteller and DuBois BSA use centimetres and kilograms.
Corrected calcium uses 0.8\*(4-albumin) in mg/dL/g/dL or
0.02\*(40-albumin) in mmol/L/g/L; this conventional estimate is not
measured ionized calcium and can be inaccurate with altered protein or
pH. Anion gap includes potassium only when supplied; negative gaps are
retained.

HbA1c ranges use ADA 2026 boundaries 5.7/6.5 percent or 39/48 mmol/mol
directly, without rounding or converting between the two published unit
conventions. Boundaries belong to the higher category. These nonpregnant
diagnostic ranges do not establish a diagnosis by themselves.

WHO 2024 Table 2 anaemia cutoffs in g/L are 105 (6-23 months), 110
(24-59 months), 115 (5-11 years), 120 (12-14 years and nonpregnant women
15-65 years), 130 (men 15-65 years), and 110/105/110 in pregnancy
trimesters 1/2/3. Age below 6 months or 66 years and above has no
supported threshold and gives NA. Unknown sex and unknown pregnancy when
needed give NA. No altitude or smoking correction is inferred; supply
appropriately adjusted haemoglobin when the protocol requires it.
Equality with a cutoff is not anaemia.

Missing/invalid arithmetic becomes private NA; unavailable inputs retain
unavailability. Numeric results compose with the existing numeric
presentation and same-event expression facilities. Independently
selected source values do not imply contemporaneity.

</div>

<div class="section level2">

## References

ESC/EAS 2016, doi:10.1016/j.atherosclerosis.2016.08.018 (Friedewald).
FDA ICH E14, section 3.1.1 (QTc). Mosteller 1987,
doi:10.1056/NEJM198710223171717; DuBois and DuBois 1916, as reproduced
in the eviQ Body Surface Area Calculator. KDOQI Bone Metabolism
guideline 6 (corrected calcium). Kraut and Madias 2007,
doi:10.2215/CJN.03020906 (anion gap). ADA Standards of Care 2026,
doi:10.2337/dc26-S002, Tables 2.1-2.2 (HbA1c). WHO 2024, ISBN
9789240088542, Table 2 (anaemia).

</div>

<div class="section level2">

## Examples

<div class="sourceCode">

``` r
# Illustrative protocol identifiers: replace concepts and source units with
# the study's validated declarations. These are recipes, not patient values.
lab <- function(concept, coordinate) {
  event <- omop_event("measurement", concept, unit = omop_unit(9001L))
  value <- omop_variable(event = event,
    reducer = omop_reduce("first_value", missing = "keep"))
  omop_number(value, omop_number_spec(
    unit = omop_number_unit("unit:9001", coordinate, 1)))
}
ldl <- omop_formula_ldl_friedewald(lab(1L, "coordinate:mg_dl"),
  lab(2L, "coordinate:mg_dl"), lab(3L, "coordinate:mg_dl"))
# TC=200, HDL=50, TG=150 -> LDL=120 mg/dL; TG=400 -> NA.
qtc <- omop_formula_qtc(lab(4L, "coordinate:milliseconds"),
  lab(5L, "coordinate:seconds"), method = "bazett")
# QT=400 ms, RR=0.64 s -> Bazett QTc=500 ms.
qtc_f <- omop_formula_qtc(lab(4L, "coordinate:milliseconds"),
  lab(5L, "coordinate:seconds"), method = "fridericia")
# The same intervals give Fridericia QTc=464.158883 ms.
bsa <- omop_formula_bsa(lab(6L, "coordinate:kg"),
  lab(7L, "coordinate:cm"), method = "mosteller")
# Weight=80 kg, height=180 cm -> Mosteller BSA=2 m2.
bsa_d <- omop_formula_bsa(lab(6L, "coordinate:kg"),
  lab(7L, "coordinate:cm"), method = "dubois")
# The same height/weight give DuBois BSA=1.996421 m2.
corrected <- omop_formula_corrected_calcium(lab(8L, "coordinate:mg_dl"),
  lab(9L, "coordinate:g_dl"))
# Calcium=7.7 mg/dL, albumin=1.9 g/dL -> 9.38 mg/dL.
gap <- omop_formula_anion_gap(lab(10L, "coordinate:mmol_l"),
  lab(11L, "coordinate:mmol_l"), lab(12L, "coordinate:mmol_l"))
# Sodium=140, chloride=104, bicarbonate=24 -> gap=12 mmol/L.
gap_k <- omop_formula_anion_gap(lab(10L, "coordinate:mmol_l"),
  lab(11L, "coordinate:mmol_l"), lab(12L, "coordinate:mmol_l"),
  potassium = lab(15L, "coordinate:mmol_l"))
# With potassium=4 mmol/L the gap is 16 mmol/L.
glycaemia <- omop_formula_hba1c_category(lab(13L, "coordinate:hba1c_percent"))
# HbA1c=5.7 -> prediabetes_range; 6.5 -> diabetes_range.
glycaemia_ifcc <- omop_formula_hba1c_category(
  lab(13L, "coordinate:hba1c_mmol_mol"))
# IFCC HbA1c=39 -> prediabetes_range; 48 -> diabetes_range.
hb <- lab(14L, "coordinate:g_l")
age <- omop_age_at(omop_anchor(hb$event, which = "first", scope = "episode"),
  unit = "months")
anaemia <- omop_formula_anaemia_who(hb, age,
  omop_variable(table = "person", column = "gender_concept_id"),
  list(female = "concept:8532", male = "concept:8507"),
  pregnancy = "not_pregnant")
# A 24-month-old with Hb=109 g/L is anaemic; Hb=110 g/L is not.
recipe_to_plan(omop_recipe(variables = list(ldl = ldl, qtc = qtc, bsa = bsa,
  calcium = corrected, gap = gap, glycaemia = glycaemia, anaemia = anaemia)),
  version = 2)
#> omop_plan (language 2.0)
#>   events: lab_1, lab_2, lab_3, lab_4, lab_5, lab_6, lab_7, lab_8, lab_9, lab_10, lab_11, lab_12, lab_13, lab_14
#>   populations: base
#>   variables: ldl, qtc, bsa, calcium, gap, glycaemia, anaemia
#>   outputs: output
#>   publish: output
```

</div>

</div>

</div>
