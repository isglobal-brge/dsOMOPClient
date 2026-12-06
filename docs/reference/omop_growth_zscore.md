<div id="main" class="col-md-9" role="main">

# WHO growth z-scores and implausibility flags

<div class="ref-description section level2">

WHO growth z-scores and implausibility flags

</div>

<div class="section level2">

## Usage

<div class="sourceCode">

``` r
omop_growth_zscore(
  indicator,
  age,
  sex,
  weight = NULL,
  height = NULL,
  sex_map = NULL,
  reference = "who2006",
  age_unit = NULL,
  measure = "height",
  oedema = NULL,
  output = "zscore",
  reducer = NULL,
  number_spec = NULL
)
```

</div>

</div>

<div class="section level2">

## Arguments

-   indicator:

    One of height_for_age, weight_for_age, weight_for_height,
    bmi_for_age. Height-for-age includes recumbent length before 731
    days.

-   age:

    Typed numeric age at the measurement, in days or months.

-   sex:

    Typed numeric variable in unit 1 with WHO codes 1=male, 2=female, or
    a categorical variable with an explicit sex_map.

-   weight, height:

    Typed numeric variables in coordinate:kg and coordinate:cm.

-   sex_map:

    Optional disjoint female/male stable category keys.

-   reference:

    who2006 or who2007. No automatic reference switching.

-   age_unit:

    days or months; defaults to days for 2006, months for 2007.

-   measure:

    Recorded position: height (standing) or length (recumbent).

-   oedema:

    Optional unit-1 indicator, 0 absent, 1 present; unknown propagates
    for weight indicators. NULL explicitly assumes no oedema.

-   output:

    zscore, flag (WHO z-score limits), or position_flag (standing height
    below 9 months, WHO 2006); flags are 0/1, missing when undefined.

-   reducer:

    Optional numeric reducer for aligned event operands.

-   number_spec:

    Optional ordinary numeric presentation.

</div>

<div class="section level2">

## Value

An ordinary numeric variable, computed privately on each server.

</div>

<div class="section level2">

## Details

WHO LMS: ((y/M)^L-1)/(L\*S), with log(y/M)/S when L=0. Weight and BMI
indicators use WHO's linear extension beyond +/-3 SD. Results are
rounded to two decimals as in anthro/anthroplus, then flagged outside
\[-6,6\] for height, \[-6,5\] for weight-for-age and \[-5,5\] for
weight-for-height/BMI. Flagged z-scores remain available as private
values; request output="flag" as a companion variable. Ordinary units,
bins, categories and rounding compose.

WHO 2006 uses rounded age in days (half up) below 60 unrounded months;
WHO 2007 interpolates LMS at fractional months, from 60 to below 229
months (weight-for-age below 121 months). Months are 30.4375 days when
converting. There is no 2007 weight-for-height reference. Length/height
outside the weight-for-length 45–110 cm or weight-for-height 65–120 cm
tables is missing. WHO 2006 marks standing height below 9 months as an
implausible position (position_flag=1) and uses the unadjusted
measurement, matching anthro. From 9 months it adds 0.7 cm to standing
height below 731 days, or subtracts 0.7 cm from recumbent length
thereafter; WHO 2007 uses standing height. BMI is calculated from this
adjusted height. Nonpositive measurements, unknown sex and unsupported
ages give private NA z-scores and z-score flags. The separate position
flag uses only age and recorded position: missing/negative age is NA,
otherwise it tests standing height below 9 months in WHO 2006. Align age
and measurements in the recipe; scalar operands in event expressions
need explicit broadcast.

The server automatically installs WHO's CRAN packages anthro and
anthroplus and calls their exported anthro_zscores() and
anthroplus_zscores() functions. Reference tables remain in those
dependencies. See the WHO documentation:
<https://www.who.int/tools/child-growth-standards/software> and
<https://www.who.int/tools/growth-reference-data-for-5to19-years/application-tools>.

</div>

<div class="section level2">

## Examples

<div class="sourceCode">

``` r
# Bind each operand to the same child's assessment in a real recipe.
height_event <- omop_event("measurement", 3036277,
  unit = omop_unit(8582))
height <- omop_number(omop_variable(event = height_event,
  reducer = omop_reduce("last_value", missing = "keep")),
  omop_number_spec(unit = omop_number_unit("unit:8582",
    "coordinate:cm", factor = 1)))
age <- omop_age_at(omop_anchor(height_event, which = "last"), unit = "days")
sex <- omop_variable(table = "person", column = "gender_concept_id")
z <- omop_growth_zscore("height_for_age", age, sex, height = height,
  sex_map = list(male = "concept:8507", female = "concept:8532"),
  reference = "who2006", measure = "length")
# At age 0 days, a boy's length 49.8842 cm has z=0 and flag=0.
```

</div>

</div>

</div>
