# 24\. Starting from the recipe library

**What you will learn**

Find a study template, inspect its assumptions, supply your study inputs
and analyse its published columns. Save the resulting recipe so the
selection rules can be reused.

**You need:** an existing Opal login at `https://localhost:8443`, with
`omop.questionnaire` attached and its connections in `conns`, as in
[Getting
started](https://isglobal-brge.github.io/dsOMOPClient/articles/book-00-start.md).
The questionnaire’s education question is **900001** and outpatient
visits are **9202**, found in [Finding the concept IDs you
need](https://isglobal-brge.github.io/dsOMOPClient/articles/book-04-vocabulary.md).

## Find a starting point

The recipe library supplies ordinary recipes for baseline
characteristics, history, drug use, survival, panels and matching.
Searching the catalogue is local: it describes definitions, without
estimating support at your sites.

``` r
recipe_library_list(category = "socioeconomic")[c("id", "title")]
```

| id                                 | title               |
| :--------------------------------- | :------------------ |
| socioeconomic.education            | Education           |
| socioeconomic.employment           | Employment          |
| socioeconomic.numeric\_observation | Numeric observation |

Choose education for a coded answer. Numeric observations require a
numeric event and an explicit unit or scale policy; an education concept
ID is a category, not a numeric score. Search across categories with a
literal phrase:

``` r
recipe_library_list(query = "survival")[c("id", "title")]
```

| id                         | title            |
| :------------------------- | :--------------- |
| survival.competing\_risk   | Competing risk   |
| survival.first\_event      | First event      |
| survival.recurrent\_events | Recurrent events |

## Read the assumptions before binding inputs

``` r
definition <- recipe_library_describe("socioeconomic.education")
definition
```

    #> socioeconomic.education / 1.1.0
    #> Assign the last recorded coded education answer before index and the number of education records in the lookback window. A missing last answer stays missing rather than being replaced by an older answer. This does not infer highest educational attainment or order education concepts.
    #>
    #> Required inputs: index, education
    #> Defaults:
    #>   select = "first_eligible"
    #>   lookback = 365L
    #> Publishes: education
    #> Inspect $documentation and $shared_semantics for policies,
    #> $expanded_template for the recipe, and $output_schema for columns.

The required inputs are the entry event and the education concept set.
The description’s `documentation` and `shared_semantics` fields retain
the complete policies. The template selects the first eligible entry per
person and the last answer in the preceding 365 days. The entry day is
excluded. A last missing answer stays missing; the template does not
substitute an earlier answer. Coverage must be unambiguous at entry, but
a full year of prior observation is not an eligibility requirement.
These are scientific choices to check, not defaults to accept without
reading.

## Bind and publish the recipe

Use the entry identified by the description when instantiating. Both the
chosen catalogue definition and the bound study inputs travel with the
recipe.

``` r
education <- recipe_library_instantiate("socioeconomic.education",
  version = definition$template_version,
  index = omop_event("visit_occurrence", 9202L), education = 900001L)
```

`recipe_to_code(education)` gives the ordinary constructor expansion,
and `definition$expanded_template` retains the unbound definition. The
output has one row per selected episode, with an education category and
a source-record count. It is not a table of questionnaire response rows.

``` r
published <- recipe_execute(education, out = c(education = "D_education"),
  datasources = conns)
recipe_codebook(published)[[1]]$columns[c("name", "semantic_type", "r_type")]
```

| name                   | semantic\_type | r\_type   |
| :--------------------- | :------------- | :-------- |
| row\_id                | key            | character |
| cohort\_row\_id        | key            | character |
| person\_id             | key            | character |
| education\_concept\_id | concept        | factor    |
| education\_records     | numeric        | integer   |

Publication assigns the table on the server. It does not download the
rows. The codebook describes the assigned columns; a concept-valued
column is a factor, and its internal factor positions are not OMOP
concept IDs.

``` r
ds.omop.table("D_education", "education_concept_id", useNA = "always",
  datasources = conns)
```

    #> Combined (all valid sites): education_concept_id
    #> D_education$education_concept_id
    #>  Secondary_education University_education                   NA
    #>                   12                   12                   12
    #>
    #> By site:
    #>                                 study
    #> D_education$education_concept_id site
    #>             Secondary_education    12
    #>             University_education   12
    #>             NA                     12

There are 12 Secondary answers, 12 University answers and 12 missing
answers. The missing answers belong to people with an eligible visit but
no education answer in the window. They remain in the population.

The usual disclosure checks apply to every template. A small final
population can refuse publication; a published column can still have a
withheld aggregate. Read a table’s validity message before interpreting
counts. If suppression is appropriate for the intended table, `small =
"missing"` uses the ordinary small-category and secondary-suppression
rules; it does not recover withheld counts. Explicitly skipping a small
site changes the contributing population and must be reported as such.

## Save the study definition

``` r
recipe_save(education, "education-study.json")
restored <- recipe_load("education-study.json")
identical(recipe_to_plan(restored), recipe_to_plan(education))
```

    #> [1] TRUE

The saved recipe retains its inputs and library provenance. It can be
edited with the recipe functions taught in earlier chapters; an edited
recipe is a custom study, and its provenance does not certify unchanged
template rules. Keep its execution codebook and data-source record too,
as in [Checking and recording a
study](https://isglobal-brge.github.io/dsOMOPClient/articles/book-17-reproduce.md).

## Exercises

**1. Shorten the baseline window.** Require the last answer in the 30
days before entry. Does the population change, or just its measured
characteristic?

Solution 1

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

|                 | EstimatedMean | Nmissing | Nvalid | Ntotal |
| :-------------- | ------------: | -------: | -----: | -----: |
| studiesCombined |             0 |        0 |     36 |     36 |

All 36 selected episodes remain. The mean source-record count is zero:
the answers now fall outside the window, leaving their education
category missing. Changing a variable’s window does not add an
eligibility filter. An unavailable answer must not be interpreted as a
negative answer.

**2. Prepare a numeric template without running it.** Which input is
still needed after choosing an entry event?

Solution 2

``` r
numeric_template <- recipe_library_instantiate("socioeconomic.numeric_observation",
  index = omop_event("visit_occurrence", 9202L))
recipe_params(numeric_template)
```

    #> $select
    #> omop_param 'select' (string, default first_eligible): Selection among index candidates
    #>
    #> $measure
    #> omop_param 'measure' (event)
    #>
    #> $lookback
    #> omop_param 'lookback' (integer, default 365)

`measure` still needs an event. Bind the questionnaire weight and its
kilogram unit explicitly; this defines a scale without guessing from
patient records.

``` r
weight <- recipe_bind(numeric_template,
  measure = omop_event("measurement", 950002L, unit = omop_unit(9529L)))
recipe_execute(weight, out = c(numeric_observation = "D_baseline_weight"),
  datasources = conns)
dsBaseClient::ds.mean("D_baseline_weight$numeric_value", type = "combine",
  datasources = conns)$Global.Mean
```

|                 | EstimatedMean | Nmissing | Nvalid | Ntotal |
| :-------------- | ------------: | -------: | -----: | -----: |
| studiesCombined |            80 |        0 |     36 |     36 |

The mean baseline weight is 80 kg: each group contributes 12 values at
60, 80 or 100 kg. The later 66 kg measurement does not enter the
baseline window.

## Recap

Search by the analysis you need, inspect the template’s population and
policies, bind explicit study inputs, and analyse the published columns
through protected methods. Save the resulting recipe alongside its
codebook and source record.

**Next:** [25. Finding and running catalogue
analyses](https://isglobal-brge.github.io/dsOMOPClient/articles/book-25-analyses.md).
