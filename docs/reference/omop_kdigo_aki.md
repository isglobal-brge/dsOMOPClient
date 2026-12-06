<div id="main" class="col-md-9" role="main">

# KDIGO acute kidney injury stages from serial creatinine

<div class="ref-description section level2">

KDIGO acute kidney injury stages from serial creatinine

</div>

<div class="section level2">

## Usage

<div class="sourceCode">

``` r
omop_kdigo_aki(
  creatinine,
  reducer = omop_reduce("max"),
  time_precision = "datetime",
  number_spec = NULL
)
```

</div>

</div>

<div class="section level2">

## Arguments

-   creatinine:

    Unreduced omop_number_rows from a direct measurement or observation
    event, presented in coordinate:creatinine_mg_dl,
    coordinate:idms_creatinine_mg_dl or coordinate:creatinine_umol_l.

-   reducer:

    Numeric omop_reduce; defaults to maximum stage. Its window selects
    assessment samples, retaining earlier samples for the lookback.

-   time_precision:

    datetime (default) uses recorded UTC CDM timestamps; date explicitly
    treats recorded dates as midnight, a calendar-day approximation.

-   number_spec:

    Optional ordinary numeric presentation.

</div>

<div class="section level2">

## Value

An ordinary numeric variable containing stage 0–3 or NA, computed
privately on the server and released only by the existing release gate.

</div>

<div class="section level2">

## Details

For each sample compare creatinine to the strictly earlier minimum
within 48 hours and within 7 days, including the outer boundary. AKI is
a rise of at least 0.3 mg/dL in 48 hours or a ratio of at least 1.5 in 7
days. Stage 2 starts at ratio 2; stage 3 at ratio 3, or creatinine at
least 4 mg/dL after meeting an acute-rise criterion. Micromol/L divides
by 88.4. This is the creatinine branch of KDIGO 2012, not the
urine-output, renal replacement therapy or paediatric eGFR branches. A
value of 0 means no rise among the available qualifying samples, not
exclusion of all clinical AKI.

Missing/nonpositive creatinine, missing or inconsistent timestamps, and
no prior valid sample produce private NA. Samples at identical times
never serve as each other's baseline. Default datetime mode never infers
times from dates; date mode cannot distinguish samples within the same
day. Lookbacks stay inside the source's declared person/episode
association. Source predicates apply before assessment, so do not
prefilter away baselines. Numeric rounding, flags, bins and categories
compose on the resulting stage.

</div>

<div class="section level2">

## References

KDIGO 2012 Acute Kidney Injury guideline, section 2.1, Table 2; Table 10
cases A–E provide worked serial-creatinine examples.
<https://kdigo.org/wp-content/uploads/2019/01/KDIGO-2012-AKI-Guideline-English.pdf>

</div>

<div class="section level2">

## Examples

<div class="sourceCode">

``` r
scr <- omop_event("measurement", 3016723,
  unit = omop_unit(8840))
values <- omop_number(omop_number_rows(scr),
  omop_number_spec(unit = omop_number_unit("unit:8840",
    "coordinate:creatinine_mg_dl", factor = 1)))
aki <- omop_kdigo_aki(values, omop_reduce("max", window = omop_window(0, 7)))
# KDIGO Table 10 case A: 1.0, 1.3, 1.5, 2.0, 1.0 mg/dL on days
# 0,1,2,3,7 has maximum stage 2. Missing baseline alone gives NA.
any_aki <- omop_number_flag(aki, op = "ge", thresholds = 1)
```

</div>

</div>

</div>
