<div id="main" class="col-md-9" role="main">

# 4. Finding the concept IDs you need

<div class="learn-box">

**What you will learn**

Search for a meaning, inspect its hierarchy and clinical use, then save
a concept set.

</div>

**You need:** the client packages and the Opal login from [Getting
started](https://isglobal-brge.github.io/dsOMOPClient/articles/book-00-start.md).
This chapter starts with `omop.gibleed`; later sections switch to the
questionnaire resources and `omop.synthea`.

<div class="section level2">

## Start this chapter

<div id="cb1" class="sourceCode">

``` r
library(dsOMOPClient)
conns <- ds.omop.login("https://localhost:8443", user = "administrator",
  password = "password", resource = "omop.gibleed", server = "site")$conns
```

</div>

</div>

<div class="section level2">

## Search a name, then narrow the meaning

A concept is a public vocabulary meaning with a stable numeric ID. Its
**domain** is the kind of fact, such as Condition or Measurement; its
**vocabulary** is the coding system. Standard concepts (`S`) are
preferred OMOP targets. Classification concepts (`C`) group meanings;
non-standard source codes may map to standard ones.

<div id="cb2" class="sourceCode">

``` r
hits <- ds.omop.concept.search("Asthma", datasources = conns)$pooled
hits[c("concept_id", "concept_name", "domain_id", "vocabulary_id")]
```

</div>

The word matches Asthma, Childhood asthma and Asthma screening, a
procedure. Keep the ID beside the name: a familiar word alone does not
specify which meaning you intend.

<div id="cb3" class="sourceCode">

``` r
conditions <- ds.omop.concept.search("Asthma", domain = "Condition",
  vocabulary = "SNOMED", standard_only = TRUE, valid = TRUE, datasources = conns)$pooled
conditions[c("concept_id", "concept_name", "standard_concept", "concept_class_id")]
asthma_id <- conditions$concept_id[conditions$concept_name == "Asthma"]
```

</div>

Asthma is **317009** and Childhood asthma is **4051466**. Both are
standard SNOMED clinical findings in the Condition domain. The filters
state the intended kind of code; they have not yet selected any people.

</div>

<div class="section level2">

## Read a concept and its mappings

Look up the chosen ID to confirm its identity:

<div id="cb4" class="sourceCode">

``` r
asthma_info <- ds.omop.concept.lookup(asthma_id, datasources = conns)$pooled
asthma_info
```

</div>

The lookup confirms that 317009 means Asthma. For vocabulary validity
dates, use the richer search metadata:

<div id="cb5" class="sourceCode">

``` r
conditions[conditions$concept_id == asthma_id,
  c("concept_id", "concept_name", "valid_start_date", "valid_end_date", "invalid_reason")]
```

</div>

The validity interval is about the vocabulary entry, not patients’
diagnosis dates. A missing `invalid_reason` means the entry has not been
marked invalid.

A **Maps to** relationship connects a source code to its standard
target. Find gastrointestinal haemorrhage to see a real mapping in this
vocabulary:

<div id="cb6" class="sourceCode">

``` r
bleeding <- ds.omop.concept.search("Gastrointestinal hemorrhage", domain = "Condition",
  datasources = conns)$pooled
bleeding[c("concept_id", "concept_name", "vocabulary_id", "standard_concept")]
bleeding_id <- bleeding$concept_id[bleeding$concept_name == "Gastrointestinal hemorrhage"]
```

</div>

The standard SNOMED concept is **192671**. Inspect the mapping edges
touching it:

<div id="cb7" class="sourceCode">

``` r
mappings <- ds.omop.concept.relationships(bleeding_id,
  relationship_id = "Maps to", datasources = conns)$pooled
mappings[c("concept_id", "related_concept_id", "related_concept_name",
  "relationship_id", "direction")]
```

</div>

`reverse` means the related concept **35208414** is the source of the
mapping into the requested target **192671**. Inspect that source code
explicitly:

<div id="cb8" class="sourceCode">

``` r
source_code <- ds.omop.concept.search(NULL, concept_id = 35208414L,
  standard_only = FALSE, datasources = conns)$pooled
source_code[c("concept_id", "concept_name", "vocabulary_id",
  "concept_code", "standard_concept")]
```

</div>

The source is ICD10CM **K92.2**, Gastrointestinal hemorrhage,
unspecified; its standard status is missing. It maps to the standard
SNOMED target. A mapping translates a code; adding descendants instead
broadens a clinical definition.

</div>

<div class="section level2">

## Walk down and up the hierarchy

Descendants are more specific meanings; ancestors are broader meanings.
Inspect them before including a whole branch in your study.

<div id="cb9" class="sourceCode">

``` r
desc <- ds.omop.concept.descendants(asthma_id, include_self = FALSE, datasources = conns)$pooled
desc[c("concept_id", "concept_name")]
child_id <- desc$concept_id[desc$concept_name == "Childhood asthma"]
```

</div>

Childhood asthma (4051466) is a descendant of Asthma (317009). A set
that includes descendants will include both meanings unless you exclude
one.

<div id="cb10" class="sourceCode">

``` r
parents <- ds.omop.concept.ancestors(child_id, datasources = conns)$pooled
parents[parents$direction == "ancestor",
  c("concept_id", "concept_name", "direction")]
```

</div>

The `ancestor` row leads back to Asthma. This API can return both
directions; selecting `direction == "ancestor"` is what makes this an
upward walk.

</div>

<div class="section level2">

## Check that the concept occurs here

A catalogue entry does not establish clinical use. Despite its name,
`concept.prevalence()` returns protected **person counts** by default. A
prevalence estimate would also need a defined population, period and
denominator.

<div id="cb11" class="sourceCode">

``` r
use <- ds.omop.concept.prevalence("condition_occurrence", metric = "persons",
  top_n = 20, type = "both", datasources = conns)$pooled
use[use$concept_id %in% c(asthma_id, child_id, bleeding_id),
  c("concept_id", "concept_name", "n_persons")]
```

</div>

The top 20 results contain only supported concepts and exact person
counts. A concept absent from this top list need not have zero use; the
targeted locator below answers that question.

Locate both IDs to check which tables and columns actually use them:

<div id="cb12" class="sourceCode">

``` r
locations <- ds.omop.concept.locate(c(asthma_id, child_id), type = "both", datasources = conns)$pooled
locations$concept_name <- conditions$concept_name[match(locations$concept_id, conditions$concept_id)]
locations[locations$table_name == "condition_occurrence",
  c("concept_id", "concept_name", "table_name", "n_records", "n_persons")]
```

</div>

Both Asthma and Childhood asthma have recorded use. Looking only for the
seed would miss records in this branch. Released counts are exact; a
small nonzero cell or insufficient distinct-person support withholds the
whole table.

</div>

<div class="section level2">

## Save the definition, including exclusions

A concept set records your selection rule, including whether descendants
belong. It is a local definition, not a list of patients.

<div id="cb13" class="sourceCode">

``` r
asthma <- omop_concept_set(asthma_id, descendants = TRUE)
concept_file <- "book-concepts.rds"
saveRDS(list(asthma = asthma), concept_file)
asthma
```

</div>

The printed definition includes the seed and requests its descendants.
`book-concepts.rds` now stores that definition for reuse. Setting
`descendants = FALSE` would select only the seed.

**Exercise 1.** Keep Asthma’s children but exclude the seed itself. Save
the set and read it back. Does the saved definition preserve the
exclusion?

Solution

<div id="cb14" class="sourceCode">

``` r
children_only <- omop_concept_set(asthma_id, descendants = TRUE,
  exclude = omop_concept_set(asthma_id, descendants = FALSE))
saved_sets <- readRDS(concept_file)
saved_sets$children_only <- children_only
saveRDS(saved_sets, concept_file)
saved_sets <- readRDS(concept_file)
saved_sets$children_only
```

</div>

The reloaded definition still requests descendants and excludes 317009
itself. An excluded set could also include descendants if you wanted to
remove an entire branch. This file contains definitions, not patient
data.

</div>

<div class="section level2">

## Find inpatient and outpatient visits

Use `visit_concept_id` for the setting; `visit_type_concept_id`
describes the record’s provenance. Discover the settings before using
their IDs:

<div id="cb15" class="sourceCode">

``` r
visit_hits <- ds.omop.concept.search("Visit", domain = "Visit", datasources = conns)$pooled
visit_catalogue <- visit_hits[visit_hits$concept_name %in%
  c("Inpatient Visit", "Outpatient Visit"), ]
visit_catalogue[c("concept_id", "concept_name", "standard_concept")]
visit_ids <- setNames(visit_catalogue$concept_id, visit_catalogue$concept_name)
visit_sets <- lapply(visit_ids, omop_concept_set)
```

</div>

Inpatient Visit is **9201** and Outpatient Visit is **9202**. Both exist
in the vocabulary. Check their clinical use separately:

<div id="cb16" class="sourceCode">

``` r
visit_use <- ds.omop.concept.locate(unname(visit_ids), type = "both", datasources = conns)$pooled
visit_use$concept_name <- names(visit_ids)[match(visit_use$concept_id, visit_ids)]
visit_use[c("concept_id", "concept_name", "n_records", "n_persons")]
```

</div>

The public GiBleed data record only inpatient visits; Outpatient Visit
is unused. Released record and person counts are exact. In a private
dataset, an unavailable locator table can also indicate suppression.

</div>

<div class="section level2">

## Find the questionnaire questions, answers and causes

Switch to the separate synthetic dataset described in [chapter
0](https://isglobal-brge.github.io/dsOMOPClient/articles/book-00-start.html#the-resources-on-the-server).
Its local question and answer codes are teaching examples, not codes to
copy into a clinical study.

<div id="cb17" class="sourceCode">

``` r
ds.omop.disconnect(datasources = conns)
ds.omop.connect(resource = "omop.questionnaire", datasources = conns)
```

</div>

<div id="cb18" class="sourceCode">

``` r
questionnaire <- ds.omop.concept.search(NULL, standard_only = FALSE,
  limit = 100, datasources = conns)$pooled
questionnaire[c("concept_id", "concept_name", "domain_id")]
question_ids <- setNames(questionnaire$concept_id, questionnaire$concept_name)
education_set <- omop_concept_set(unname(question_ids["Education question"]))
cause_sets <- lapply(question_ids[c("Myocardial infarction", "Pneumonia")], omop_concept_set)
```

</div>

Education question **900001** selects observations; Secondary **900101**
and University **900102** are its coded answers. Fever question
**900002** uses Yes **900301** and No **900302**. The death causes are
Myocardial infarction **900201** and Pneumonia **900202**. Visits use
the Visit domain. Study medicine **950001** supports drug-history
lessons; weight **950002**, with kilogram **9529**, supports numeric
exercises. The default local question and cause codes have no external
mapping or hierarchy.

<div id="cb19" class="sourceCode">

``` r
question_presence <- ds.omop.concept.prevalence("observation", type = "both", datasources = conns)$pooled
question_presence[c("concept_id", "concept_name", "n_persons")]
```

</div>

The public dataset has 24 respondents to each question. The released
person counts are exact after the server’s small-cell checks pass.

<div id="cb20" class="sourceCode">

``` r
cause_use <- ds.omop.concept.locate(unname(question_ids[c("Myocardial infarction", "Pneumonia")]),
  type = "both", datasources = conns)$pooled
cause_use$concept_name <- names(question_ids)[match(cause_use$concept_id, question_ids)]
cause_use[c("concept_id", "concept_name", "table_name", "n_records", "n_persons")]
```

</div>

The dataset has 24 people with infarction and 12 with pneumonia.
Released counts report these totals exactly when all cells pass the
server’s checks.

**Exercise 2.** ATC classes are classification concepts. Can a
standard-only search miss them even when they are present? Use the
optional teaching catalogue.

Solution

<div id="cb21" class="sourceCode">

``` r
ds.omop.disconnect(datasources = conns)
ds.omop.connect(resource = "omop.questionnaire_vocab", datasources = conns)
```

</div>

<div id="cb22" class="sourceCode">

``` r
atc_default <- ds.omop.concept.search(NULL, vocabulary = "ATC", datasources = conns)$pooled
atc_default
```

</div>

`NULL` means the search returned no matching concepts: the default asks
for standard concepts (`S`). Request classification concepts (`C`)
instead:

<div id="cb23" class="sourceCode">

``` r
atc <- ds.omop.concept.search(NULL, vocabulary = "ATC", standard = "C", datasources = conns)$pooled
atc[c("concept_id", "concept_name", "standard_concept")]
```

</div>

Two classes appear: **960001** and **960002**. These are explicitly
invented teaching classes, used in the drug-utilisation lesson. The
lesson here is the search filter: a missing standard-only hit does not
prove a class is absent.

</div>

<div class="section level2">

## Find haemoglobin, glucose and their units in Synthea

Switch to the numeric resource. The vocabulary spells haemoglobin
“Hemoglobin”. Select a precise test and specimen, rather than every name
containing the word.

<div id="cb24" class="sourceCode">

``` r
ds.omop.disconnect(datasources = conns)
ds.omop.connect(resource = "omop.synthea", datasources = conns)
```

</div>

<div id="cb25" class="sourceCode">

``` r
lab_hits <- ds.omop.concept.search("Hemoglobin", domain = "Measurement", datasources = conns)$pooled
lab_hits[c("concept_id", "concept_name", "standard_concept")]
hb_id <- lab_hits$concept_id[lab_hits$concept_name == "Hemoglobin [Mass/volume] in Blood"]
```

</div>

Choose **3000963**, Hemoglobin \[Mass/volume\] in Blood. A panel and a
haemoglobin fraction are different measurements even though their names
share the word.

<div id="cb26" class="sourceCode">

``` r
glucose_hits <- ds.omop.concept.search("Glucose", domain = "Measurement", datasources = conns)$pooled
glucose_hits[c("concept_id", "concept_name", "standard_concept")]
glucose_id <- glucose_hits$concept_id[glucose_hits$concept_name == "Glucose [Mass/volume] in Blood"]
lab_sets <- list(haemoglobin = omop_concept_set(hb_id), glucose = omop_concept_set(glucose_id))
```

</div>

Blood glucose is **3000483**, recorded in **8840**, milligram per
deciliter (mg/dL). The locator reports exact counts when its complete
table passes the checks. The separate Serum or Plasma concept has
records from only one person in this public source, so a table including
it is withheld. Do not combine specimens merely to increase the sample.

<div id="cb27" class="sourceCode">

``` r
units <- ds.omop.value.counts("measurement", "unit_concept_id", concept_id = hb_id,
  type = "both", datasources = conns)$pooled
names(units)[names(units) == "value"] <- "unit_concept_id"
units[c("unit_concept_id", "concept_name", "n")]
```

</div>

Haemoglobin uses **8713**, gram per deciliter (g/dL), for 105–109
recorded values. The count describes recorded unit use; a unit’s mere
presence in the vocabulary would not establish this.

<div class="section level3">

### When a unit count is withheld

For Serum or Plasma glucose, the requested unit count lacks enough
support. Keep the server’s explanation instead of treating an
unavailable result as zero:

<div id="cb28" class="sourceCode">

``` r
serum_glucose_id <- glucose_hits$concept_id[glucose_hits$concept_name ==
  "Glucose [Mass/volume] in Serum or Plasma"]
serum_glucose_units <- ds.omop.value.counts("measurement", "unit_concept_id",
  concept_id = serum_glucose_id, type = "both", datasources = conns)
serum_glucose_units$meta$warnings
```

</div>

The aggregate is unavailable; this does not establish that the concept
has no records. Use the separately selected Blood glucose for the next
exercise.

**Exercise 3.** Check Blood glucose’s unit and add the lab and
questionnaire sets to `book-concepts.rds` without discarding the saved
asthma exclusions.

Solution

<div id="cb29" class="sourceCode">

``` r
glucose_units <- ds.omop.value.counts("measurement", "unit_concept_id",
  concept_id = glucose_id, type = "both", datasources = conns)$pooled
names(glucose_units)[names(glucose_units) == "value"] <- "unit_concept_id"
glucose_units[c("unit_concept_id", "concept_name", "n")]
saved_sets <- readRDS(concept_file)
saved_sets$sets <- lab_sets
saved_sets$visit_sets <- visit_sets
saved_sets$education <- education_set
saved_sets$causes <- cause_sets
saved_sets$questionnaire_catalogue <- questionnaire
saved_sets$glucose_catalogue <- glucose_hits
saveRDS(saved_sets, concept_file)
```

</div>

Blood glucose uses **8840**, milligram per deciliter (mg/dL), for
225–229 records. Reading the file before adding entries preserves
`asthma` and `children_only`. To reuse education in your own later
session, read `readRDS("book-concepts.rds")$education`. The following
chapters name the IDs from this catalogue so they can also run
independently in a fresh session.

</div>

</div>

<div class="section level2">

## Find measured BMI and its recorded unit

Measured BMI is a recorded value, distinct from calculating it from
height and weight.

<div id="cb30" class="sourceCode">

``` r
bmi_hits <- ds.omop.concept.search("Body mass index", domain = "Measurement",
  vocabulary = "LOINC", datasources = conns)$pooled
bmi_hits[c("concept_id", "concept_name", "standard_concept")]
bmi_id <- bmi_hits$concept_id[bmi_hits$concept_name == "Body mass index (BMI) [Ratio]"]
```

</div>

Choose the standard LOINC measurement **3038553**, Body mass index (BMI)
\[Ratio\]. The repeated-measures chapter uses this definition.

<div id="cb31" class="sourceCode">

``` r
bmi_use <- ds.omop.concept.locate(bmi_id, type = "both", datasources = conns)$pooled
bmi_use$concept_name <- bmi_hits$concept_name[match(bmi_use$concept_id, bmi_hits$concept_id)]
bmi_use[c("concept_id", "concept_name", "n_records", "n_persons")]
```

</div>

The record count exceeds the person count, showing repeated
measurements. Check the recorded unit before summarising those values:

<div id="cb32" class="sourceCode">

``` r
bmi_units <- ds.omop.value.counts("measurement", "unit_concept_id",
  concept_id = bmi_id, type = "both", datasources = conns)$pooled
names(bmi_units)[names(bmi_units) == "value"] <- "unit_concept_id"
bmi_units[c("unit_concept_id", "concept_name", "n")]
saved_sets <- readRDS(concept_file)
saved_sets$measured_bmi <- omop_concept_set(bmi_id)
saved_sets$bmi_units <- bmi_units
saveRDS(saved_sets, concept_file)
```

</div>

BMI uses **9531**, kilogram per square meter. The saved set and unit
record preserve both parts of the measurement definition.

</div>

<div class="section level2">

## Recap

Search, inspect meanings and mappings, check the hierarchy and clinical
use, then save the definition. Keep IDs alongside names during
discovery; analysis tables can then present the selected concepts as
named categories.

**Next:** [5. A first
recipe](https://isglobal-brge.github.io/dsOMOPClient/articles/book-05-recipe.md).

</div>

</div>
