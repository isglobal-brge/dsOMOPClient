<div id="main" class="col-md-9" role="main">

# Build and save a study workflow

These workflows create ordinary recipes on your computer. Replace the
illustrative concept definitions and units with your study protocol.
Building, explaining, saving and loading a recipe does not run it or
retrieve patient rows.

<div id="baseline-and-follow-up-on-the-same-roster"
class="section level2">

## Baseline and follow-up on the same roster

Select the last measurement before entry and the first measurement in a
declared follow-up window. The output contains both values, their
difference, ratio and percentage change. Here the visit is the index and
the numeric event has an explicit unit policy.

<div id="cb1" class="sourceCode">

``` r
index <- omop_event("visit_occurrence", 9201L)
measure <- omop_event("measurement", 3025315L, unit = omop_unit(9529L))
change <- recipe_study_change(index, measure,
  baseline = omop_window(-90L, -1L), followup = omop_window(30L, 90L))
recipe_explain(change)
#> Recipe overview
#> Produces: 'change': a table of variables per indexed episode.
#> Data: measurement; visit_occurrence.
#> Population: 'study': people indexed by event 'visit_occurrence_9201' (first eligible).
#> Privacy: patient rows stay on each server. Final outputs must pass its minimum-person rule; small results may be refused or suppressed. Further summaries keep their own disclosure checks.
#> Use detail = "semantics" for variables, time windows and all rules.
```

</div>

For baseline 10 and follow-up 15, the outputs are difference 5, ratio
1.5 and percentage change 50. Baseline zero keeps a defined difference
but makes the ratio and percentage change missing. A missing selected
measurement remains missing; the workflow does not silently choose
another observation. Negative denominators are allowed. The windows are
inclusive, and do not require complete observation of every day. Add a
population observation rule if your protocol requires it.
`select = "all"` retains separate index episodes.

<div id="cb2" class="sourceCode">

``` r
book <- recipe_codebook(change)
columns <- book[[1L]]$columns
columns[, c("stable_key", "r_type", "unit")]
#>       stable_key    r_type           unit
#> 1         row_id character not_applicable
#> 2  cohort_row_id character not_applicable
#> 3      person_id character not_applicable
#> 4       baseline    double      unit:9529
#> 5       followup    double      unit:9529
#> 6     difference    double      unit:9529
#> 7          ratio    double              1
#> 8 percent_change    double        percent
columns$interoperability[[match("difference", columns$stable_key)]]$time_window
#> $reference
#> [1] "index unless the declaration names another anchor"
#>
#> $status
#> [1] "declared"
#>
#> $windows
#> $windows$`variable/derived/inputs/1/variable/reducer`
#> $windows$`variable/derived/inputs/1/variable/reducer`$anchor
#> [1] "index"
#>
#> $windows$`variable/derived/inputs/1/variable/reducer`$declaration
#> $windows$`variable/derived/inputs/1/variable/reducer`$declaration$start
#> [1] -90
#>
#> $windows$`variable/derived/inputs/1/variable/reducer`$declaration$end
#> [1] -1
#>
#> $windows$`variable/derived/inputs/1/variable/reducer`$declaration$anchor
#> [1] "index"
#>
#>
#>
#> $windows$`variable/derived/inputs/2/variable/reducer`
#> $windows$`variable/derived/inputs/2/variable/reducer`$anchor
#> [1] "index"
#>
#> $windows$`variable/derived/inputs/2/variable/reducer`$declaration
#> $windows$`variable/derived/inputs/2/variable/reducer`$declaration$start
#> [1] 30
#>
#> $windows$`variable/derived/inputs/2/variable/reducer`$declaration$end
#> [1] 90
#>
#> $windows$`variable/derived/inputs/2/variable/reducer`$declaration$anchor
#> [1] "index"
#>
#>
#>
#>
#> $interpretation
#> [1] "Declared selection bounds; never observed dates or proof of coverage."
```

</div>

Every column has one interoperability declaration. It describes
selection and production, not observed dates, occurrence or site
support. An unconnected recipe cannot claim a site’s CDM version. After
execution, the codebook uses the already admitted schema and cached
connection versions, without another server call.

</div>

<div id="cohort-comparison-and-survival" class="section level2">

## Cohort comparison and survival

The library’s names describe the output and study pattern. Inspect
`recipe_library_describe(id)` before choosing one. This
active-comparator workflow uses the library’s new-user and
baseline/survival definitions on a common roster. The example drug and
outcome IDs below are placeholders, not clinical definitions.

<div id="cb3" class="sourceCode">

``` r
outcome <- omop_event("condition_occurrence", 990005L)
comparison <- recipe_library_instantiate("cohort.active_comparator",
  drug_a = 990006L, drug_b = 990007L, outcome = outcome)
survival <- recipe_library_instantiate("survival.first_event",
  index = index, outcome = outcome, horizon = 365L)
invisible(recipe_to_plan(comparison, version = 2L))
```

</div>

Use `survival.competing_risk` for declared competing outcomes and
`survival.recurrent_events` for repeated events. These create analysis
tables; the eventual model has its own disclosure rules. A chosen cohort
definition does not establish exchangeability or a causal treatment
effect.

</div>

<div id="adherence-and-longitudinal-measurements"
class="section level2">

## Adherence and longitudinal measurements

<div id="cb4" class="sourceCode">

``` r
adherence <- recipe_library_instantiate("drug.adherence_components",
  index = index, drug = 990006L, horizon = 365L)
panel_measure <- omop_event("measurement", 3025315L,
  unit = omop_unit(9529L), name = "measure")
panel <- recipe_library_instantiate("panel.measurements",
  index = index, measure = panel_measure, bin_days = 30L,
  horizon = 365L, lookback = 90L, expire = 30L)
events <- recipe_library_instantiate("longitudinal.event_log",
  index = index, source_a = measure, source_b = outcome)
```

</div>

The adherence template supplies covered-day and denominator components;
consult its documented observation and overlap policies before defining
a ratio. Panel carry-forward has explicit lookback and expiry limits.
`panel.incidence` and `panel.sccs` provide other existing period-table
patterns. Repeated records do not increase distinct-person support at
release.

</div>

<div id="add-a-derived-variable" class="section level2">

## Add a derived variable

Use a pinned formula when its definition fits the protocol, and explicit
units and selection windows for its inputs. This example expresses a
selected weight and height in the coordinates the BMI formula requires.

<div id="cb5" class="sourceCode">

``` r
selected <- function(event) omop_variable(event = event,
  reducer = omop_reduce("last_value", window = omop_window(-90L, -1L),
    missing = "keep"))
weight <- omop_number(selected(measure),
  omop_number_spec(unit = omop_number_unit("unit:9529", "coordinate:kg", 1)))
height <- omop_number(selected(omop_event("measurement", 3036277L,
  unit = omop_unit(8582L))),
  omop_number_spec(unit = omop_number_unit("unit:8582", "coordinate:metres", 0.01)))
clinical <- omop_recipe(variables = list(bmi = omop_formula_bmi(weight, height)),
  populations = list(omop_population("study", index = omop_index(index))),
  outputs = list(omop_output("clinical", rows = "study", columns = "bmi")))
```

</div>

Separate last measurements need not be contemporaneous. Add an
appropriate alignment rule if the study requires it. Formula definitions
and expanded inputs remain in the recipe and codebook. Score workflows
are discoverable with `recipe_library_list(category = "comorbidity")`.

</div>

<div id="save-the-study-and-choose-a-release-route"
class="section level2">

## Save the study and choose a release route

<div id="cb6" class="sourceCode">

``` r
template <- recipe_library_instantiate("demographics.baseline")
template <- recipe_remove_variable(template, "ethnicity")
study <- recipe_study_bundle(
  recipes = list(change = change, comparison = comparison, survival = survival,
    adherence = adherence, panel = panel, events = events, clinical = clinical),
  templates = list(custom_baseline = template),
  parameters = list(followup_days = c(30L, 90L)), name = "Example study")
path <- tempfile(fileext = ".json")
recipe_study_save(study, path)
restored <- recipe_study_load(path)
restored
#> Example study: 7 recipe(s), 1 template(s).
#> Use $recipes, $templates and $parameters to inspect or continue the study.
unlink(path)
ds.omop.routes("longitudinal")
#> Analysis routes — client registries (offline)
#>   longitudinal: final release gate.
#> Use print(x, detail = "full") for APIs, conditions and reasons.
#> Execution applies the current checks; this guide does not approve a release.
```

</div>

The bundle preserves customised definitions and unbound parameters,
checks artifact and bound-plan digests, and checks installed client and
library versions. An integrity mismatch stops loading.
`version_check = "warn"` allows inspection across version mismatches but
still checks digests. Checksums do not authenticate the file’s author.
Only explicitly supplied public study material belongs in the bundle.

With a connected study, the following commands publish the private table
and inspect its codebook. They do not retrieve the patient rows to your
computer.

<div id="cb7" class="sourceCode">

``` r
result <- recipe_execute(restored$recipes$change, out = c(change = "StudyChange"),
  datasources = conns)
recipe_codebook(result)
# Metadata-only conditional guidance for a particular registered analysis:
ds.omop.routes(analysis = "achilles.401", datasources = conns)
```

</div>

`ds.omop.routes()` answers from the package registries. A successful
table release does not guarantee that its counts, distributions or
models can be released. The analysis endpoint’s gates and the actual
result’s disclosure rule remain authoritative.

</div>

</div>
