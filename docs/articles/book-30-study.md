<div id="main" class="col-md-9" role="main">

# 30. A complete study record

<div class="learn-box">

**What you will learn**

Build a baseline/follow-up comparison, inspect its OHDSI codebook
declarations, find a protection route and save several definitions in
one study bundle.

</div>

**You need:** an existing localhost Opal session with
`omop.questionnaire` attached and connections in `conns`. Outpatient
visits are **9202**, teaching weight is **950002**, and kilograms are
**9529**, as in earlier chapters.

<div class="section level2">

## Define baseline and follow-up separately

Use the first eligible outpatient visit as entry. Select the last
baseline record on days −365 to −1 and the first follow-up record on
days 1 to 365. The entry day belongs to neither window.

<div id="cb1" class="sourceCode">

``` r
change <- recipe_study_change(
  index = omop_event("visit_occurrence", 9202L),
  measure = omop_event("measurement", 950002L, unit = omop_unit(9529L)),
  baseline = omop_window(-365, -1), followup = omop_window(1, 365))
recipe_explain(change, offline = TRUE)
```

</div>

This is an editable ordinary recipe. It produces `baseline`, `followup`,
`difference`, `ratio` and `percent_change`, one row per selected
episode. The selection windows do not require complete observation
throughout either year. Add that eligibility requirement explicitly when
the study needs it.

<div id="cb2" class="sourceCode">

``` r
published <- recipe_execute(change, out = c(change = "D_change"), datasources = conns)
dsBaseClient::ds.mean("D_change$difference", type = "combine",
  datasources = conns)$Global.Mean
dsBaseClient::ds.numNA("D_change$difference", datasources = conns)
```

</div>

Twelve episodes have weights 60 then 66 kg, so their mean change is 6
kg. The other 24 selected episodes lack a follow-up value and keep
missing change. They are not removed from the population and do not
contribute a zero change. For the complete pairs, ratio is 1.1 and
percentage change is 10.

The last baseline and first follow-up record use `missing = "keep"`; a
missing selected record is not replaced by a farther record. Zero
baseline leaves difference defined but makes ratio and percentage change
missing. Negative baselines are allowed, so a percentage’s
interpretation depends on the measure. These are descriptive
within-person changes, not a causal treatment effect.

</div>

<div class="section level2">

## Read the codebook as a declaration

<div id="cb3" class="sourceCode">

``` r
columns <- recipe_codebook(published)[[1]]$columns
columns[c("name", "semantic_type", "r_type")]
```

</div>

The admitted codebook describes the assigned output. Each column also
has an `interoperability` record for its concept role, inputs, time
windows and method.

<div id="cb4" class="sourceCode">

``` r
baseline_declaration <- columns$interoperability[[which(columns$name == "baseline")]]
baseline_declaration$concept_namespace
baseline_declaration$inputs[[1]]$selection
baseline_declaration$time_window$windows[["variable/reducer"]]$declaration
```

</div>

The baseline numeric value is not a concept ID; its **selection input**
uses a vocabulary concept. The window describes the requested rule, not
observed dates or proof of coverage. The complete record retains method
provenance and cached CDM/package information. Unknown vocabulary or
source information stays unknown; the codebook does not infer it from
numeric IDs or patient values.

`recipe_codebook(change)` can describe a prospective recipe before
execution. Keep the admitted codebook too, because it describes the
output that actually passed publication. Neither codebook is a
patient-data extract.

</div>

<div class="section level2">

## Find an appropriate analysis route

<div id="cb5" class="sourceCode">

``` r
ds.omop.routes(question = "distributions")
```

</div>

Offline guidance lists registered ways to answer common questions. It
does not test private support or guarantee that a release will succeed.
Downstream model functions retain their own disclosure checks.

For a specific catalogue analysis, request guidance from the connected
server’s registry. This asks for static declarations, not patient
counts.

<div id="cb6" class="sourceCode">

``` r
routes <- ds.omop.routes(analysis = "dsomop:achilles.1", datasources = conns)
print(routes, detail = "full")
```

</div>

Read the condition and reason, including any scope or fallback
restriction. As in chapter 25, the optional-domain warning concerns
other catalogue entries. The runtime answer’s disclosure rule remains
authoritative. A route description does not authorize an unavailable
field or lower a minimum-person threshold.

</div>

<div class="section level2">

## Put related definitions in a bundle

A study often has both fully bound recipes and templates awaiting
inputs. Here we save the change recipe with a baseline template and
explicit public parameters. No connection or result object is needed.

<div id="cb7" class="sourceCode">

``` r
baseline_template <- recipe_library_instantiate("demographics.baseline")
bundle <- recipe_study_bundle(
  recipes = list(weight_change = change),
  templates = list(baseline = baseline_template),
  parameters = list(weight_concept = 950002L, weight_unit = 9529L,
    baseline_days = c(-365L, -1L), followup_days = c(1L, 365L)),
  name = "Weight follow-up study")
bundle
recipe_study_save(bundle, "weight-study.json")
```

</div>

The JSON bundle stores definitions, public parameters, provenance and
integrity checks. It does not automatically collect results or
credentials. Explicit text and literals are visible in the file, so keep
them as public study material. Save admitted codebooks and source
metadata separately, as in [chapter
17](https://isglobal-brge.github.io/dsOMOPClient/articles/book-17-reproduce.md).

<div id="cb8" class="sourceCode">

``` r
restored <- recipe_study_load("weight-study.json")
all.equal(recipe_to_plan(restored$recipes$weight_change), recipe_to_plan(change))
recipe_params(restored$templates$baseline)
```

</div>

The plans compare equal; JSON can normalize R integer storage to numeric
without changing the definition. The template still needs its index.
Loading checks payload and artifact integrity and installed-definition
compatibility. It does not execute recipes or connect to a server.
Checksums detect corruption; they do not authenticate an author who
deliberately recomputes them.

</div>

<div class="section level2">

## Exercise: keep a changed protocol as a separate recipe

Create a comparison restricted to days 1–30 after entry and add it to
the study.

Solution

<div id="cb9" class="sourceCode">

``` r
early <- recipe_study_change(
  index = omop_event("visit_occurrence", 9202L),
  measure = omop_event("measurement", 950002L, unit = omop_unit(9529L)),
  followup = omop_window(1, 30))
expanded <- recipe_study_bundle(
  recipes = c(bundle$recipes, list(early_change = early)),
  templates = bundle$templates,
  parameters = c(bundle$parameters, list(early_followup_days = c(1L, 30L))),
  name = "Weight follow-up comparisons")
expanded
recipe_study_save(expanded, "weight-comparisons.json")
```

</div>

This keeps the earlier template and parameters while recording both
definitions and the additional follow-up window. A shorter measurement
window can change missingness without changing eligibility. To change
the population, edit its eligibility rules and inspect attrition
separately.

**Next:** [31. Interoperable covariates, risk windows and
results](https://isglobal-brge.github.io/dsOMOPClient/articles/book-31-interoperability.md).

</div>

</div>
