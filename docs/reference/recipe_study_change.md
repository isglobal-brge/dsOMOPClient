# Compare baseline and follow-up measurements in one indexed study

Creates an ordinary language-2 recipe with five columns: baseline,
followup, difference (followup minus baseline), ratio (followup divided
by baseline), and percent\_change (100 times difference divided by
baseline). Selection and arithmetic occur privately on the server when
the recipe is executed.

## Usage

``` r
recipe_study_change(
  index,
  measure,
  baseline = omop_window(-365L, -1L),
  followup = omop_window(1L, 365L),
  select = "first_eligible"
)
```

## Arguments

  - index:
    
    Typed event defining study entry.

  - measure:
    
    Numeric measurement or observation event with an explicit
    `omop_unit()` policy. Define the clinical concept and comparable
    scale.

  - baseline, followup:
    
    Index-relative windows. Defaults are days -365 to -1 and 1 to 365,
    inclusive. Windows must be ordered and disjoint.

  - select:
    
    Index selection, using the recipe library's conventions:
    first\_eligible, first, last or all.

## Value

An editable `omop_recipe`, with episode grain, output `change`, and
provenance ID `study.baseline_followup`, version 1.0.0.

## Details

The last baseline record and first follow-up record are selected with
`missing = "keep"`. A missing selected value is not replaced by a more
distant measurement. Ties follow the native reducer's stable ordering.
Zero baseline makes ratio and percentage change NA; difference remains
defined. Negative denominators are permitted. Windows describe
selection, not complete observation or a causal treatment effect.
Coverage uses the library defaults (unique, drop ambiguous/missing, gap
zero). No full-window coverage restriction is added. Repeated index
episodes stay separate. Intermediate variables are private; publication
and later aggregates keep their existing gates. Use
`recipe_library_list()` for complementary cohort, survival, adherence
and longitudinal workflows; see
[study\_patterns](https://isglobal-brge.github.io/dsOMOPClient/reference/study_patterns.md).

## Examples

``` r
change <- recipe_study_change(
  index = omop_event("visit_occurrence", 9201),
  measure = omop_event("measurement", 3025315, unit = omop_unit(9529)),
  followup = omop_window(30L, 90L))
recipe_explain(change)
recipe_codebook(change)
```
