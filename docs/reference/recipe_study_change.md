<div id="main" class="col-md-9" role="main">

# Compare baseline and follow-up measurements in one indexed study

<div class="ref-description section level2">

Creates an ordinary language-2 recipe with five columns: baseline,
followup, difference (followup minus baseline), ratio (followup divided
by baseline), and percent_change (100 times difference divided by
baseline). Selection and arithmetic occur privately on the server when
the recipe is executed.

</div>

<div class="section level2">

## Usage

<div class="sourceCode">

``` r
recipe_study_change(
  index,
  measure,
  baseline = omop_window(-365L, -1L),
  followup = omop_window(1L, 365L),
  select = "first_eligible"
)
```

</div>

</div>

<div class="section level2">

## Arguments

-   index:

    Typed event defining study entry.

-   measure:

    Numeric measurement or observation event with an explicit
    `omop_unit()` policy. Define the clinical concept and comparable
    scale.

-   baseline, followup:

    Index-relative windows. Defaults are days -365 to -1 and 1 to 365,
    inclusive. Windows must be ordered and disjoint.

-   select:

    Index selection, using the recipe library's conventions:
    first_eligible, first, last or all.

</div>

<div class="section level2">

## Value

An editable `omop_recipe`, with episode grain, output `change`, and
provenance ID `study.baseline_followup`, version 1.0.0.

</div>

<div class="section level2">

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
[study_patterns](https://isglobal-brge.github.io/dsOMOPClient/reference/study_patterns.md).

</div>

<div class="section level2">

## Examples

<div class="sourceCode">

``` r
change <- recipe_study_change(
  index = omop_event("visit_occurrence", 9201),
  measure = omop_event("measurement", 3025315, unit = omop_unit(9529)),
  followup = omop_window(30L, 90L))
recipe_explain(change)
#> Recipe overview
#> Produces: 'change': a table of variables per indexed episode.
#> Data: measurement; visit_occurrence.
#> Population: 'study': people indexed by event 'visit_occurrence_9201' (first eligible).
#> Privacy: patient rows stay on each server. Final outputs must pass its minimum-person rule; small results may be refused or suppressed. Further summaries keep their own disclosure checks.
#> Use detail = "semantics" for variables, time windows and all rules.
recipe_codebook(change)
#> $`change/change`
#> $`change/change`$schema_version
#> [1] "codebook-1"
#>
#> $`change/change`$plan_digest
#> [1] "d11c4d5f8f274688c87c97edf99032e5ebbd4af66a062b93d2de2764f6b82a8f"
#>
#> $`change/change`$output
#> [1] "change"
#>
#> $`change/change`$component
#> [1] "change"
#>
#> $`change/change`$status
#> [1] "prospective"
#>
#> $`change/change`$formulas
#> list()
#>
#> $`change/change`$row_grain
#> [1] "episode"
#>
#> $`change/change`$row_keys
#> $`change/change`$row_keys[[1]]
#> [1] "row_id"
#>
#> $`change/change`$row_keys[[2]]
#> [1] "cohort_row_id"
#>
#> $`change/change`$row_keys[[3]]
#> [1] "person_id"
#>
#>
#> $`change/change`$release_contract_digest
#> NULL
#>
#> $`change/change`$columns
#>       stable_key           name                          meaning semantic_type
#> 1         row_id         row_id           Output key role row_id           key
#> 2  cohort_row_id  cohort_row_id    Output key role cohort_row_id           key
#> 3      person_id      person_id        Output key role person_id           key
#> 4       baseline       baseline       Declared variable baseline       numeric
#> 5       followup       followup       Declared variable followup       numeric
#> 6     difference     difference     Declared variable difference       numeric
#> 7          ratio          ratio          Declared variable ratio       numeric
#> 8 percent_change percent_change Declared variable percent_change       numeric
#>      r_type storage_type           unit privacy_class
#> 1 character   unresolved not_applicable    unresolved
#> 2 character   unresolved not_applicable    unresolved
#> 3 character   unresolved not_applicable    unresolved
#> 4    double   unresolved      unit:9529    unresolved
#> 5    double   unresolved      unit:9529    unresolved
#> 6    double   unresolved      unit:9529    unresolved
#> 7    double   unresolved              1    unresolved
#> 8    double   unresolved        percent    unresolved
#>                                                    aggregate_policy
#> 1 Existing endpoint admission; unresolved for unrequested endpoints
#> 2 Existing endpoint admission; unresolved for unrequested endpoints
#> 3 Existing endpoint admission; unresolved for unrequested endpoints
#> 4 Existing endpoint admission; unresolved for unrequested endpoints
#> 5 Existing endpoint admission; unresolved for unrequested endpoints
#> 6 Existing endpoint admission; unresolved for unrequested endpoints
#> 7 Existing endpoint admission; unresolved for unrequested endpoints
#> 8 Existing endpoint admission; unresolved for unrequested endpoints
#>                                                                               missing_policy
#> 1 Ordinary available NA follows the declaration; unavailable and undefined anchors remain NA
#> 2 Ordinary available NA follows the declaration; unavailable and undefined anchors remain NA
#> 3 Ordinary available NA follows the declaration; unavailable and undefined anchors remain NA
#> 4 Ordinary available NA follows the declaration; unavailable and undefined anchors remain NA
#> 5 Ordinary available NA follows the declaration; unavailable and undefined anchors remain NA
#> 6 Ordinary available NA follows the declaration; unavailable and undefined anchors remain NA
#> 7 Ordinary available NA follows the declaration; unavailable and undefined anchors remain NA
#> 8 Ordinary available NA follows the declaration; unavailable and undefined anchors remain NA
#>   completeness levels aliases ordered reference contrasts   derivation
#> 1   unresolved                                            NULL, list()
#> 2   unresolved                                            NULL, list()
#> 3   unresolved                                            NULL, list()
#> 4   unresolved                                            list(sou....
#> 5   unresolved                                            list(sou....
#> 6   unresolved                                            list(der....
#> 7   unresolved                                            list(der....
#> 8   unresolved                                            list(der....
#>     provenance interoperability
#> 1 public p....     ohdsi-de....
#> 2 public p....     ohdsi-de....
#> 3 public p....     ohdsi-de....
#> 4 public p....     ohdsi-de....
#> 5 public p....     ohdsi-de....
#> 6 public p....     ohdsi-de....
#> 7 public p....     ohdsi-de....
#> 8 public p....     ohdsi-de....
#>
#>
```

</div>

</div>

</div>
