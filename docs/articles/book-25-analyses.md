<div id="main" class="col-md-9" role="main">

# 25. Finding and running catalogue analyses

<div class="learn-box">

**What you will learn**

Find an analysis, read its definition and availability, run a protected
answer and distinguish its disclosure controls from its scientific
meaning.

</div>

**You need:** an existing Opal login at `https://localhost:8443`, with
`omop.questionnaire_ohdsi` attached and connections in `conns`. This is
the 48-person questionnaire resource with teaching OHDSI result tables.
Twelve people have missing recorded sex in this resource.

<div class="section level2">

## Start with the question

The recipe library supplies editable study templates. The **analysis
catalogue** supplies registered questions, result readers and private
preparation routes. Its entries have full IDs, such as
`dsomop:querylibrary.G15`. Use full IDs in a saved study: a short suffix
can be ambiguous.

| Family              | What a definition describes                                                          |
|---------------------|--------------------------------------------------------------------------------------|
| QueryLibrary        | A vocabulary question or a reviewed patient summary                                  |
| Achilles            | A descriptive analysis and its protected execution route                             |
| HADES result models | A named result table, its identities and a supported reader or native alternative    |
| FeatureExtraction   | Covariate definitions in distinct standard, temporal, annual and sequence namespaces |

Being listed does not mean that an upstream algorithm can be executed in
full, or that the connected database contains its required tables.

<div id="cb1" class="sourceCode">

``` r
catalogue <- ds.omop.analysis.list(datasources = conns)
chosen <- c("dsomop:querylibrary.G15", "dsomop:querylibrary.CO06",
  "dsomop:achilles.1", "dsomop:hades.characterization.target_counts",
  "dsomop:hades.featureextraction.prespecanalyses.102")
catalogue$pooled[catalogue$pooled$name %in% chosen,
  c("name", "mode", "availability", "disclosive")]
```

</div>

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

</div>

<div class="section level2">

## Read one definition before running it

<div id="cb2" class="sourceCode">

``` r
definition <- ds.omop.analysis.get("dsomop:querylibrary.G15", datasources = conns)
definition$pooled[c("definition", "params", "scope")]
definition$pooled$disclosure[c("class", "protection", "rationale")]
```

</div>

G15 counts **vocabulary entries**, grouped by vocabulary and concept
class. It does not count people using those concepts. Its
`public_vocabulary` class reads only reviewed terminology tables; it
needs no patient-support threshold. The parameter and scope declarations
tell us that this particular question needs no study inputs.

<div id="cb3" class="sourceCode">

``` r
vocabulary <- ds.omop.analysis.run("dsomop:querylibrary.G15", datasources = conns)
vocabulary$per_site[[1]]
```

</div>

These are exact terminology counts. Do not interpret them as prevalence
or as evidence that a clinical concept occurs in the data.

</div>

<div class="section level2">

## Run a patient summary and inspect its disclosure contract

<div id="cb4" class="sourceCode">

``` r
persons <- ds.omop.analysis.get("dsomop:achilles.1", datasources = conns)
persons$pooled[c("definition", "availability")]
persons$pooled$disclosure[c("classification", "reason", "dsbase_equivalent")]
```

</div>

<div id="cb5" class="sourceCode">

``` r
answer <- ds.omop.analysis.run("dsomop:achilles.1", datasources = conns)
answer
answer$meta[c("pooling", "pooling_reason", "warnings")]
```

</div>

This answer describes people, so it has a different release contract
from G15. The practice resource has 48 people; an admitted person count
is exactly 48. Keep the result object: its per-site frames, pooling
reason and disclosure metadata explain what was actually released.

</div>

<div class="section level2">

## Match the class to the disclosure controls

Catalogue disclosure classes describe why an answer needs protection.
They are different from the column classes in [chapter
12](https://isglobal-brge.github.io/dsOMOPClient/articles/book-12-privacy.md).
The `disclosive` flag marks potential sensitivity; it does not mean that
an unsafe answer has been returned.

| Catalogue class or family                  | What you can receive                                                                                             |
|--------------------------------------------|------------------------------------------------------------------------------------------------------------------|
| `public_vocabulary`                        | Exact public terminology under a closed table and field contract                                                 |
| `structural_metadata`                      | Reviewed structural information; sensitive structural counts can still be suppressed                             |
| Person or person-supported counts          | Counts with actual distinct-person support, whole-table suppression; repeated records cannot supply extra people |
| Record distributions                       | dsBase histograms, means, SDs and fixed quantiles; exact extrema are withheld                                    |
| Native models or summaries                 | The reviewed dsBase-equivalent result with its defined estimand and disclosure rule                              |
| Result-table counts                        | Reviewed identities and verified support, with count and attrition-loss controls                                 |
| Private rows or model internals            | Server-side preparation where supported; no individual-row download                                              |
| Controller-only or unsupported definitions | A refusal or explicit route instructions                                                                         |

All OHDSI summaries use the server nfilter controls: distinct-person
support, whole-table small-cell suppression and dsBase distribution
controls. See [OHDSI
summaries](https://isglobal-brge.github.io/dsOMOPClient/articles/v08_ohdsi_summaries.md)
and the disclosure contract.

Pooling follows the returned contract. Some analyses cannot be pooled,
even when they run at one server. `type = "both"` retains per-site
results and the reason; `type = "combine"` refuses an unsupported
combination. Changing `pooling_policy` can change which populations
contribute and must be justified in the study record.

</div>

<div class="section level2">

## Find the route for a definition-only entry

<div id="cb6" class="sourceCode">

``` r
feature <- ds.omop.analysis.get(
  "dsomop:hades.featureextraction.prespecanalyses.102", datasources = conns)
feature$pooled$definition[c("analysisName", "description")]
feature$pooled[c("availability", "route_instructions")]
```

</div>

FeatureExtraction IDs belong to a namespace. A temporal definition with
the same numeric analysis ID is not interchangeable with a standard
definition. Build selected private covariates with
`omop_feature_settings()` and `omop_fe_covariate()`, then retain their
reference tables, as in [chapter
31](https://isglobal-brge.github.io/dsOMOPClient/articles/book-31-interoperability.md).

HADES is a family of tools, not one universal catalogue of algorithms. A
result-model definition may identify a readable aggregate table, an
explicitly different native estimand, or an unsupported private model
artifact.

</div>

<div class="section level2">

## Exercise: could this answer leave the server?

Inspect CO06 before requesting its original individual output.

Solution

<div id="cb7" class="sourceCode">

``` r
private <- ds.omop.analysis.get("dsomop:querylibrary.CO06", datasources = conns)
private$pooled[c("mode", "availability", "route_instructions")]
```

</div>

The catalogue identifies the private-output boundary. Use an ordinary
recipe to prepare the required variables on the server and request an
approved aggregate. Renaming a private column or choosing another alias
does not change that boundary.

**Next:** [26. OHDSI results, quality checks and cohort
exchange](https://isglobal-brge.github.io/dsOMOPClient/articles/book-26-ohdsi.md).

</div>

</div>
