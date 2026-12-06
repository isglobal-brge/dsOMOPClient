<div id="main" class="col-md-9" role="main">

# 24. Starting from the recipe library

<div class="learn-box">

**What you will learn**

Find a study template, inspect its assumptions, supply your study inputs
and analyse its published columns. Save the resulting recipe so the
selection rules can be reused.

</div>

**You need:** an existing Opal login at `https://localhost:8443`, with
`omop.questionnaire` attached and its connections in `conns`, as in
[Getting
started](https://isglobal-brge.github.io/dsOMOPClient/articles/book-00-start.md).
The questionnaire’s education question is **900001** and outpatient
visits are **9202**, found in [Finding the concept IDs you
need](https://isglobal-brge.github.io/dsOMOPClient/articles/book-04-vocabulary.md).

<div class="section level2">

## Find a starting point

The recipe library supplies ordinary recipes for baseline
characteristics, history, drug use, survival, panels and matching.
Searching the catalogue is local: it describes definitions, without
estimating support at your sites.

<div id="cb1" class="sourceCode">

``` r
recipe_library_list(category = "socioeconomic")[c("id", "title")]
```

</div>

Choose education for a coded answer. Numeric observations require a
numeric event and an explicit unit or scale policy; an education concept
ID is a category, not a numeric score. Search across categories with a
literal phrase:

<div id="cb2" class="sourceCode">

``` r
recipe_library_list(query = "survival")[c("id", "title")]
```

</div>

</div>

<div class="section level2">

## Read the assumptions before binding inputs

<div id="cb3" class="sourceCode">

``` r
definition <- recipe_library_describe("socioeconomic.education")
definition
```

</div>

The required inputs are the entry event and the education concept set.
The description’s `documentation` and `shared_semantics` fields retain
the complete policies. The template selects the first eligible entry per
person and the last answer in the preceding 365 days. The entry day is
excluded. A last missing answer stays missing; the template does not
substitute an earlier answer. Coverage must be unambiguous at entry, but
a full year of prior observation is not an eligibility requirement.
These are scientific choices to check, not defaults to accept without
reading.

</div>

<div class="section level2">

## Bind and publish the recipe

Use the entry identified by the description when instantiating. Both the
chosen catalogue definition and the bound study inputs travel with the
recipe.

<div id="cb4" class="sourceCode">

``` r
education <- recipe_library_instantiate("socioeconomic.education",
  version = definition$template_version,
  index = omop_event("visit_occurrence", 9202L), education = 900001L)
```

</div>

`recipe_to_code(education)` gives the ordinary constructor expansion,
and `definition$expanded_template` retains the unbound definition. The
output has one row per selected episode, with an education category and
a source-record count. It is not a table of questionnaire response rows.

<div id="cb5" class="sourceCode">

``` r
published <- recipe_execute(education, out = c(education = "D_education"),
  datasources = conns)
recipe_codebook(published)[[1]]$columns[c("name", "semantic_type", "r_type")]
```

</div>

Publication assigns the table on the server. It does not download the
rows. The codebook describes the assigned columns; a concept-valued
column is a factor, and its internal factor positions are not OMOP
concept IDs.

<div id="cb6" class="sourceCode">

``` r
ds.omop.table("D_education", "education_concept_id", useNA = "always",
  datasources = conns)
```

</div>

There are 12 Secondary answers, 12 University answers and 12 missing
answers. The missing answers belong to people with an eligible visit but
no education answer in the window. They remain in the population.

The usual disclosure checks apply to every template. A small final
population can refuse publication; a published column can still have a
withheld aggregate. Read a table’s validity message before interpreting
counts. If suppression is appropriate for the intended table,
`small = "missing"` uses the ordinary small-category and
secondary-suppression rules; it does not recover withheld counts.
Explicitly skipping a small site changes the contributing population and
must be reported as such.

</div>

<div class="section level2">

## Save the study definition

<div id="cb7" class="sourceCode">

``` r
recipe_save(education, "education-study.json")
restored <- recipe_load("education-study.json")
identical(recipe_to_plan(restored), recipe_to_plan(education))
```

</div>

The saved recipe retains its inputs and library provenance. It can be
edited with the recipe functions taught in earlier chapters; an edited
recipe is a custom study, and its provenance does not certify unchanged
template rules. Keep its execution codebook and data-source record too,
as in [Checking and recording a
study](https://isglobal-brge.github.io/dsOMOPClient/articles/book-17-reproduce.md).

</div>

<div class="section level2">

## Exercises

**1. Shorten the baseline window.** Require the last answer in the 30
days before entry. Does the population change, or just its measured
characteristic?

Solution 1

<div id="cb8" class="sourceCode">

``` r
recent <- recipe_library_instantiate("socioeconomic.education",
  version = definition$template_version,
  index = omop_event("visit_occurrence", 9202L), education = 900001L,
  lookback = 30L)
recipe_execute(recent, out = c(education = "D_recent_education"),
  datasources = conns)
dsBaseClient::ds.mean("D_recent_education$education_records", type = "combine",
  datasources = conns)$Global.Mean
```

</div>

All 36 selected episodes remain. The mean source-record count is zero:
the answers now fall outside the window, leaving their education
category missing. Changing a variable’s window does not add an
eligibility filter. An unavailable answer must not be interpreted as a
negative answer.

**2. Prepare a numeric template without running it.** Which input is
still needed after choosing an entry event?

Solution 2

<div id="cb9" class="sourceCode">

``` r
numeric_template <- recipe_library_instantiate("socioeconomic.numeric_observation",
  index = omop_event("visit_occurrence", 9202L))
recipe_params(numeric_template)
```

</div>

`measure` still needs an event. Bind the questionnaire weight and its
kilogram unit explicitly; this defines a scale without guessing from
patient records.

<div id="cb10" class="sourceCode">

``` r
weight <- recipe_bind(numeric_template,
  measure = omop_event("measurement", 950002L, unit = omop_unit(9529L)))
recipe_execute(weight, out = c(numeric_observation = "D_baseline_weight"),
  datasources = conns)
dsBaseClient::ds.mean("D_baseline_weight$numeric_value", type = "combine",
  datasources = conns)$Global.Mean
```

</div>

The mean baseline weight is 80 kg: each group contributes 12 values at
60, 80 or 100 kg. The later 66 kg measurement does not enter the
baseline window.

</div>

<div class="section level2">

## Recap

Search by the analysis you need, inspect the template’s population and
policies, bind explicit study inputs, and analyse the published columns
through protected methods. Save the resulting recipe alongside its
codebook and source record.

**Next:** [25. Finding and running catalogue
analyses](https://isglobal-brge.github.io/dsOMOPClient/articles/book-25-analyses.md).

</div>

</div>
