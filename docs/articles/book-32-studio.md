<div id="main" class="col-md-9" role="main">

# 32. Working in OMOP Studio

<div class="learn-box">

**What you will learn**

Open the graphical interface on an existing session, move from a
question to a recipe and retain reproducible calls and protected-result
explanations.

</div>

**You need:** the existing localhost Opal login, an attached OMOP
resource and its connections in `conns`. The examples below use
`omop.questionnaire`. Studio requires Shiny, bslib and dsBaseClient \>=
6.3.0 on your computer
(`install.packages(c("shiny", "bslib", "dsBaseClient"))`), and its
published factor tables need dsBase methods on every selected server,
whose availability appears in Settings and Overview (Unknown when method
listings cannot be read).

<div class="section level2">

## Open Studio

OMOP Studio is a Shiny interface to the same public functions used
throughout this book. It explores protected summaries, finds concepts,
builds recipes and executes them on your existing DataSHIELD
connections.

<div id="cb1" class="sourceCode">

``` r
ds.omop.studio(conns)
```

</div>

Run this in your interactive R session; the app opens in a browser. If
your resource uses a symbol other than `omop`, supply that name, for
example `ds.omop.studio(conns, symbol = "study_omop")`. Launching the
interface does not create a different database session or relax any
disclosure rule.

Closing Studio leaves the supplied connections open. You can continue
with the R calls from earlier chapters. End the DataSHIELD login
explicitly when you finish the analysis.

</div>

<div class="section level2">

## Follow a question through the interface

Use the explicit load or run buttons. A useful first exercise is to find
the education question and plan a first-visit baseline characteristic.

1.  In **Settings**, check which supplied connections are selected.
    Changing that selection clears displayed remote results, so an
    earlier table is not mistaken for a result from the new selection.
2.  In **Concepts**, search for education, inspect concept 900001 and
    add it to the basket. A vocabulary hit describes a concept; it does
    not establish patient support. Use **Explore** when you need an
    approved summary of its occurrence.
3.  In **Builder**, load the `socioeconomic.education` recipe from the
    library. Read the description, bind the outpatient entry event and
    education concept, and inspect the population, baseline window and
    missing-value policy.
4.  Read the explanation and generated R code. Use the complete
    JSON/YAML editor for constructs beyond the dedicated form controls.
    The diagram shows explicit references; the full explanation and plan
    carry the remaining semantics.
5.  In **Execute**, validate or preview, then publish to an explicit
    output name. The returned handle identifies a server-side table. In
    **Explore**, request a protected factor table to analyse its
    education categories.
6.  Save the recipe through **Builder → Full recipe**, and the generated
    R script through **Builder → Plan and code**. Save the public call
    log from **Settings**. The call log refers to `conns` symbolically;
    it does not serialize your login credentials.

The education template and its R equivalent are taught in [chapter
24](https://isglobal-brge.github.io/dsOMOPClient/articles/book-24-library.md).
Validation checks a definition and its capabilities. A preview is
protected metadata; neither is a patient-row viewer or a promise that
final publication will pass.

</div>

<div class="section level2">

## Choose the view for the task

| View        | Use it for                                                                                                             |
|-------------|------------------------------------------------------------------------------------------------------------------------|
| Overview    | Explicitly requested person, sex and domain summaries; cohort-entry age when a cohort is supplied                      |
| Explore     | Table/column discovery, prevalence, statistics, missingness, distributions, date summaries and published factor tables |
| Concepts    | Public vocabulary search, lookup, hierarchy, relationships and a concept basket                                        |
| Builder     | Recipe composition, library templates, full document editing, explanations, code and checked ATLAS exchange            |
| Execute     | Validation, protected previews, publication and returned output status                                                 |
| Queries     | Unified analysis discovery, definitions, parameters and supported runs                                                 |
| OHDSI tools | Reviewed Achilles and OHDSI result readers                                                                             |
| Settings    | Connection selection, effective disclosure settings and reproducible public calls                                      |

The full recipe editor preserves advanced declarations that have no
individual form control. ATLAS exchange uses the same checked Circe
bridge as [chapter
26](https://isglobal-brge.github.io/dsOMOPClient/articles/book-26-ohdsi.md);
unsupported expressions are refused. Use the R APIs for workflows
without a dedicated panel, such as study bundles, DQD checks or
Strategus coverage inspection.

</div>

<div class="section level2">

## Read unavailable results carefully

Studio preserves the public per-site and pooled views, disclosure rules,
warnings and refusal reasons. A missing pooled table can mean that the
registered contract does not permit pooling. A missing cell can reflect
suppression or an unavailable estimate. Neither means zero.

Published factor tables can contain zeros after an earlier publication
masked categories. Studio labels these **Zero / possibly suppressed**
because the display cannot determine which zeros were masked. It does
not reconstruct withheld counts or compute a new local pool. The rules
from [chapter
12](https://isglobal-brge.github.io/dsOMOPClient/articles/book-12-privacy.md)
and [chapter
25](https://isglobal-brge.github.io/dsOMOPClient/articles/book-25-analyses.md)
apply equally to a button click and an R call.

</div>

<div class="section level2">

## Exercise: prepare an app without opening the browser

This is useful when embedding Studio in an existing Shiny workflow.

Solution

<div id="cb2" class="sourceCode">

``` r
app <- ds.omop.studio(conns, run = FALSE)
```

</div>

`app` is a Shiny app object. Constructing it makes no server calls;
results are loaded when the interface requests them. In ordinary
interactive use, the one-line launcher at the start of this chapter is
sufficient.

Continue with the [capability
tour](https://isglobal-brge.github.io/dsOMOPClient/articles/book-showcase.md)
or return to the [study
record](https://isglobal-brge.github.io/dsOMOPClient/articles/book-30-study.md)
to assemble the definitions for your analysis.

</div>

</div>
