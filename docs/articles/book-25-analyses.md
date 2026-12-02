# 25\. Finding and running catalogue analyses

**What you will learn**

Find an analysis, read its definition and availability, run a protected
answer and distinguish its disclosure controls from its scientific
meaning.

**You need:** an existing Opal login at `https://localhost:8443`, with
`omop.questionnaire_ohdsi` attached and connections in `conns`. This is
the 48-person questionnaire resource with teaching OHDSI result tables.
Twelve people have missing recorded sex in this resource.

## Start with the question

The recipe library supplies editable study templates. The **analysis
catalogue** supplies registered questions, result readers and private
preparation routes. Its entries have full IDs, such as
`dsomop:querylibrary.G15`. Use full IDs in a saved study: a short suffix
can be ambiguous.

| Family              | What a definition describes                                                          |
| ------------------- | ------------------------------------------------------------------------------------ |
| QueryLibrary        | A vocabulary question or a reviewed patient summary                                  |
| Achilles            | A descriptive analysis and its protected execution route                             |
| HADES result models | A named result table, its identities and a supported reader or native alternative    |
| FeatureExtraction   | Covariate definitions in distinct standard, temporal, annual and sequence namespaces |

Being listed does not mean that an upstream algorithm can be executed in
full, or that the connected database contains its required tables.

``` r
catalogue <- ds.omop.analysis.list(datasources = conns)
```

    #> Warning: analysis catalog: some entries depend on resources not present: tables
    #> {care_site, provider, condition_era, device_exposure, cost, drug_era, payer_plan_period,
    #> drug_strength, location}

``` r
chosen <- c("dsomop:querylibrary.G15", "dsomop:querylibrary.CO06",
  "dsomop:achilles.1", "dsomop:hades.characterization.target_counts",
  "dsomop:hades.featureextraction.prespecanalyses.102")
catalogue$pooled[catalogue$pooled$name %in% chosen,
  c("name", "mode", "availability", "disclosive")]
```

| name                                               | mode      | availability                           | disclosive |
| :------------------------------------------------- | :-------- | :------------------------------------- | :--------- |
| dsomop:achilles.1                                  | aggregate | supported                              | TRUE       |
| dsomop:querylibrary.CO06                           | aggregate | private\_only                          | TRUE       |
| dsomop:querylibrary.G15                            | aggregate | supported                              | FALSE      |
| dsomop:hades.characterization.target\_counts       | aggregate | supported\_physical\_identity\_variant | TRUE       |
| dsomop:hades.featureextraction.prespecanalyses.102 | aggregate | private\_recipe\_adapter               | TRUE       |

The teaching resource omits some optional domains, so discovery warns
that other entries need absent tables. Check the dependencies of the
chosen entry. The pooled catalogue contains definitions that agree
across the connections. If it is unavailable, inspect
`catalogue$per_site` and `catalogue$meta$pooling_reason`. A metadata
mismatch is not a zero result.

`supported_native_variant` means that the definition describes a native
adaptation. `supported_physical_identity_variant` identifies a reviewed
result-table layout. `private_recipe_adapter` uses a private recipe, and
`interoperability_required` directs you to additional preparation or an
adapter workflow. `private_only` does not permit the original individual
output to leave the server. Read the instructions before choosing
another route.

## Read one definition before running it

``` r
definition <- ds.omop.analysis.get("dsomop:querylibrary.G15", datasources = conns)
definition$pooled[c("definition", "params", "scope")]
```

    #> $definition
    #> [1] "This query generates the list of all vocabularies in the CONCEPT table (Standard and non-standard), their class, level and frequency."
    #>
    #> $params
    #> list()
    #>
    #> $scope
    #> $scope$accepts_cohort
    #> [1] FALSE
    #>
    #> $scope$accepts_tables
    #> [1] FALSE
    #>
    #> $scope$max_tables
    #> [1] 0
    #>
    #> $scope$requires_cohort
    #> [1] FALSE

``` r
definition$pooled$disclosure[c("class", "protection", "rationale")]
```

    #> $class
    #> [1] "public_vocabulary"
    #>
    #> $protection
    #> [1] "closed_vocabulary_tables"
    #>
    #> $rationale
    #> [1] "Only public OMOP vocabulary tables are read. Vocabulary entity counts and labels contain no patient contribution; no person threshold applies."

G15 counts **vocabulary entries**, grouped by vocabulary and concept
class. It does not count people using those concepts. Its
`public_vocabulary` class reads only reviewed terminology tables; it
needs no patient-support threshold. The parameter and scope declarations
tell us that this particular question needs no study inputs.

``` r
vocabulary <- ds.omop.analysis.run("dsomop:querylibrary.G15", datasources = conns)
vocabulary$per_site[[1]]
```

| vocabulary\_id | concept\_class\_id | standard\_concept | num\_records |
| :------------- | :----------------- | :---------------- | -----------: |
| Gender         | Gender             | S                 |            2 |
| Questionnaire  | Questionnaire      | S                 |           11 |
| Visit          | Visit              | S                 |            2 |

These are exact terminology counts. Do not interpret them as prevalence
or as evidence that a clinical concept occurs in the data.

## Run a patient summary and keep its protection record

``` r
persons <- ds.omop.analysis.get("dsomop:achilles.1", datasources = conns)
persons$pooled[c("definition", "availability")]
```

    #> $definition
    #> [1] "Number of persons."
    #>
    #> $availability
    #> [1] "supported"

``` r
persons$pooled$disclosure[c("class", "protection")]
```

    #> $class
    #> [1] "person_counts"
    #>
    #> $protection
    #> [1] "minimum_person_suppression_and_banding"

``` r
answer <- ds.omop.analysis.run("dsomop:achilles.1", datasources = conns)
answer
```

    #> <dsomop_result>
    #> Servers: site
    #> Type: both (per-server and pooled results)
    #>
    #> $site
    #>   count_value
    #> 1          45
    #>
    #> $pooled: the same as $site (one server)
    #>
    #> Protection:
    #>   all servers: standard DataSHIELD controls
    #>   Standard DataSHIELD disclosure controls: small cells are removed, counts are banded and statistics need enough persons.

``` r
answer$meta$protection[[1]][c("protection", "note")]
```

    #> $protection
    #> [1] "standard"
    #>
    #> $note
    #> [1] "Standard DataSHIELD disclosure controls: small cells are removed, counts are banded and statistics need enough persons."

This answer describes people, so it has a different release contract
from G15. The practice resource has 48 people; a five-person band
beginning at 45 means 45–49, not exactly 45. Keep the result object: its
per-site frames, pooling reason and protection metadata explain what was
actually released.

## Match the class to the protection

Catalogue disclosure classes describe why an answer needs protection.
They are different from the column classes in
[chapter 12](https://isglobal-brge.github.io/dsOMOPClient/articles/book-12-privacy.md).
The `disclosive` flag marks potential sensitivity; it does not mean that
an unsafe answer has been returned.

| Catalogue class or family                  | What you can receive                                                                                             |
| ------------------------------------------ | ---------------------------------------------------------------------------------------------------------------- |
| `public_vocabulary`                        | Exact public terminology under a closed table and field contract                                                 |
| `structural_metadata`                      | Reviewed structural information; sensitive structural counts can still be suppressed and banded                  |
| Person or person-supported counts          | Counts with actual distinct-person support, suppression and banding; repeated records cannot supply extra people |
| Record distributions                       | Protected histograms or quantile intervals; raw moments or extrema can be withheld                               |
| Protected native models or summaries       | The registered bounded or deterministic-noise result, with its estimand and protection label                     |
| Result-table counts                        | Reviewed identities and verified support, with count and attrition-loss controls                                 |
| Private rows or model internals            | Server-side preparation where supported; no individual-row download                                              |
| Controller-only or unsupported definitions | A refusal or explicit route instructions                                                                         |

For noise-bearing results, `fixed_synopsis` describes a bounded vector’s
noise mechanism before exact support checks. `realised_sticky` describes
heuristic reuse of deterministic noise for the realised contributions.
`mixed` identifies separate standard and protected blocks. `standard`
and `standard_fallback` retain their stated gates and masks, without a
differential-privacy claim. None of these labels promises differential
privacy for the entire sequence of API calls. Do not assume that every
analysis adds noise.

Pooling follows the returned contract. Some analyses cannot be pooled,
even when they run at one server. `type = "both"` retains per-site
results and the reason; `type = "combine"` refuses an unsupported
combination. Changing `pooling_policy` can change which populations
contribute and must be justified in the study record.

## Find the route for a definition-only entry

``` r
feature <- ds.omop.analysis.get(
  "dsomop:hades.featureextraction.prespecanalyses.102", datasources = conns)
feature$pooled$definition[c("analysisName", "description")]
```

    #> $analysisName
    #> [1] "ConditionOccurrenceLongTerm"
    #>
    #> $description
    #> [1] "One covariate per condition in the condition_occurrence table starting in the long term window."

``` r
feature$pooled[c("availability", "route_instructions")]
```

    #> $availability
    #> [1] "private_recipe_adapter"
    #>
    #> $route_instructions
    #> [1] "Upstream covariates are private person rows. Prepare them server-side with a typed recipe; use client omop_feature_settings() and omop_fe_covariate() for supported pinned templates and exact IDs, then release an ordinary protected recipe summary. omop_fe_references() provides public reference declarations; this catalogue entry does not read a physical person-covariate table."

FeatureExtraction IDs belong to a namespace. A temporal definition with
the same numeric analysis ID is not interchangeable with a standard
definition. Build selected private covariates with
`omop_feature_settings()` and `omop_fe_covariate()`, then retain their
reference tables, as in
[chapter 31](https://isglobal-brge.github.io/dsOMOPClient/articles/book-31-interoperability.md).

HADES is a family of tools, not one universal catalogue of algorithms. A
result-model definition may identify a readable aggregate table, an
explicitly different native estimand, or an unsupported private model
artifact.

## Exercise: could this answer leave the server?

Inspect CO06 before requesting its original individual output.

Solution

``` r
private <- ds.omop.analysis.get("dsomop:querylibrary.CO06", datasources = conns)
private$pooled[c("mode", "availability", "route_instructions")]
```

    #> $mode
    #> [1] "aggregate"
    #>
    #> $availability
    #> [1] "private_only"
    #>
    #> $route_instructions
    #> [1] "QueryLibrary CO06 selects one person or one episode. Retain the result privately through a typed recipe/plan assignment. Individual rows and selected-person statistics cannot be released."

The catalogue identifies the private-output boundary. Use an ordinary
recipe to prepare the required variables on the server and request an
approved aggregate. Renaming a private column or choosing another alias
does not change that boundary.

**Next:** [26. OHDSI results, quality checks and cohort
exchange](https://isglobal-brge.github.io/dsOMOPClient/articles/book-26-ohdsi.md).
