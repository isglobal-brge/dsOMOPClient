# 30\. A complete study record

**What you will learn**

Build a baseline/follow-up comparison, inspect its OHDSI codebook
declarations, find a protection route and save several definitions in
one study bundle.

**You need:** an existing localhost Opal session with
`omop.questionnaire` attached and connections in `conns`. Outpatient
visits are **9202**, teaching weight is **950002**, and kilograms are
**9529**, as in earlier chapters.

## Define baseline and follow-up separately

Use the first eligible outpatient visit as entry. Select the last
baseline record on days −365 to −1 and the first follow-up record on
days 1 to 365. The entry day belongs to neither window.

``` r
change <- recipe_study_change(
  index = omop_event("visit_occurrence", 9202L),
  measure = omop_event("measurement", 950002L, unit = omop_unit(9529L)),
  baseline = omop_window(-365, -1), followup = omop_window(1, 365))
recipe_explain(change, offline = TRUE)
```

    #> Recipe overview
    #> Produces: 'change': a table of variables per indexed episode.
    #> Data: measurement; visit_occurrence.
    #> Population: 'study': people indexed by event 'visit_occurrence_9202' (first eligible).
    #> Privacy: patient rows stay on each server. Final outputs must pass its minimum-person rule; small results may be refused or suppressed. Further summaries keep their own disclosure checks.
    #> Use detail = "semantics" for variables, time windows and all rules.

This is an editable ordinary recipe. It produces `baseline`, `followup`,
`difference`, `ratio` and `percent_change`, one row per selected
episode. The selection windows do not require complete observation
throughout either year. Add that eligibility requirement explicitly when
the study needs it.

``` r
published <- recipe_execute(change, out = c(change = "D_change"), datasources = conns)
dsBaseClient::ds.mean("D_change$difference", type = "combine",
  datasources = conns)$Global.Mean
```

|                 | EstimatedMean | Nmissing | Nvalid | Ntotal |
| :-------------- | ------------: | -------: | -----: | -----: |
| studiesCombined |             6 |       24 |     12 |     36 |

``` r
dsBaseClient::ds.numNA("D_change$difference", datasources = conns)
```

    #> $site
    #> [1] 24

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

## Read the codebook as a declaration

``` r
columns <- recipe_codebook(published)[[1]]$columns
columns[c("name", "semantic_type", "r_type")]
```

| name            | semantic\_type | r\_type   |
| :-------------- | :------------- | :-------- |
| row\_id         | key            | character |
| cohort\_row\_id | key            | character |
| person\_id      | key            | character |
| baseline        | numeric        | double    |
| followup        | numeric        | double    |
| difference      | numeric        | double    |
| ratio           | numeric        | double    |
| percent\_change | numeric        | double    |

The admitted codebook describes the assigned output. Each column also
has an `interoperability` record for its concept role, inputs, time
windows and method.

``` r
baseline_declaration <- columns$interoperability[[which(columns$name == "baseline")]]
baseline_declaration$concept_namespace
```

    #> [1] "not_applicable"

``` r
baseline_declaration$inputs[[1]]$selection
```

    #> $table
    #> [1] "measurement"
    #>
    #> $column
    #> [1] "measurement_concept_id"
    #>
    #> $role
    #> [1] "domain"
    #>
    #> $namespace
    #> [1] "vocabulary"
    #>
    #> $standard
    #> [1] "standard_role"
    #>
    #> $vocabulary_id
    #> [1] "unresolved"

``` r
baseline_declaration$time_window$windows[["variable/reducer"]]$declaration
```

    #> $start
    #> [1] -365
    #>
    #> $end
    #> [1] -1
    #>
    #> $anchor
    #> [1] "index"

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

## Find an appropriate analysis route

``` r
ds.omop.routes(question = "distributions")
```

    #> Analysis routes — client registries (offline)
    #>   distributions: small-cell suppression; DP or heuristic noise, according to the contract.
    #> Use print(x, detail = "full") for APIs, conditions and reasons.
    #> Execution applies the current checks; this guide does not approve a release.

Offline guidance lists registered ways to answer common questions. It
does not test private support or guarantee that a release will succeed.
Downstream model functions retain their own disclosure checks.

For a specific catalogue analysis, request guidance from the connected
server’s registry. This asks for static declarations, not patient
counts.

``` r
routes <- ds.omop.routes(analysis = "dsomop:achilles.1", datasources = conns)
```

    #> Warning: analysis catalog: some entries depend on resources not present: tables
    #> {care_site, condition_occurrence, provider, condition_era, device_exposure,
    #> procedure_occurrence, cost, drug_era, payer_plan_period, drug_strength, concept_synonym,
    #> concept_relationship, relationship, location}

``` r
print(routes, detail = "full")
```

    #> Analysis routes — server catalogue declarations (runtime availability unchecked)
    #>                 id question                  api                  route
    #>  dsomop:achilles.1    ohdsi ds.omop.analysis.run small_cell_suppression
    #>                  when
    #>  Current mode is auto
    #>                                                                          why pooling
    #>  The standard route checks support, suppresses small cells and bands counts.
    #>  server
    #>    site
    #> Execution applies the current checks; this guide does not approve a release.

Read the condition and reason, including any scope or fallback
restriction. As in chapter 25, the optional-domain warning concerns
other catalogue entries. The runtime answer’s protection label remains
authoritative. A route description does not authorize an unavailable
field or lower a minimum-person threshold.

## Put related definitions in a bundle

A study often has both fully bound recipes and templates awaiting
inputs. Here we save the change recipe with a baseline template and
explicit public parameters. No connection or result object is needed.

``` r
baseline_template <- recipe_library_instantiate("demographics.baseline")
bundle <- recipe_study_bundle(
  recipes = list(weight_change = change),
  templates = list(baseline = baseline_template),
  parameters = list(weight_concept = 950002L, weight_unit = 9529L,
    baseline_days = c(-365L, -1L), followup_days = c(1L, 365L)),
  name = "Weight follow-up study")
bundle
```

    #> Weight follow-up study: 1 recipe(s), 1 template(s).
    #> Use $recipes, $templates and $parameters to inspect or continue the study.

``` r
recipe_study_save(bundle, "weight-study.json")
```

The JSON bundle stores definitions, public parameters, provenance and
integrity checks. It does not automatically collect results or
credentials. Explicit text and literals are visible in the file, so keep
them as public study material. Save admitted codebooks and source
metadata separately, as in
[chapter 17](https://isglobal-brge.github.io/dsOMOPClient/articles/book-17-reproduce.md).

``` r
restored <- recipe_study_load("weight-study.json")
all.equal(recipe_to_plan(restored$recipes$weight_change), recipe_to_plan(change))
```

    #> [1] TRUE

``` r
recipe_params(restored$templates$baseline)
```

    #> $index
    #> omop_param 'index' (event): Event or era defining entry
    #>
    #> $select
    #> omop_param 'select' (string, default first_eligible): Selection among index candidates
    #>
    #> $lookback
    #> omop_param 'lookback' (integer, default 365)

The plans compare equal; JSON can normalize R integer storage to numeric
without changing the definition. The template still needs its index.
Loading checks payload and artifact integrity and installed-definition
compatibility. It does not execute recipes or connect to a server.
Checksums detect corruption; they do not authenticate an author who
deliberately recomputes them.

## Exercise: keep a changed protocol as a separate recipe

Create a comparison restricted to days 1–30 after entry and add it to
the study.

Solution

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
```

    #> Weight follow-up comparisons: 2 recipe(s), 1 template(s).
    #> Use $recipes, $templates and $parameters to inspect or continue the study.

``` r
recipe_study_save(expanded, "weight-comparisons.json")
```

This keeps the earlier template and parameters while recording both
definitions and the additional follow-up window. A shorter measurement
window can change missingness without changing eligibility. To change
the population, edit its eligibility rules and inspect attrition
separately.

**Next:** [31. Interoperable covariates, risk windows and
results](https://isglobal-brge.github.io/dsOMOPClient/articles/book-31-interoperability.md).
