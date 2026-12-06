<div id="main" class="col-md-9" role="main">

# Keep a study's recipes, templates and parameters together

<div class="ref-description section level2">

Bundles are local JSON files containing ordinary recipe declarations,
customised library templates and explicitly supplied public parameters.
They never connect to a server or collect results, patient rows or
session credentials. Treat free text and supplied parameter values as
study material that will be visible to anyone receiving the file.

</div>

<div class="section level2">

## Usage

<div class="sourceCode">

``` r
recipe_study_bundle(
  recipes = list(),
  templates = list(),
  parameters = list(),
  name = NULL
)

recipe_study_save(bundle, file)

recipe_study_load(file, version_check = c("error", "warn"))
```

</div>

</div>

<div class="section level2">

## Arguments

-   recipes:

    Named list of study recipes, possibly still parameterised.

-   templates:

    Named list of customised or unbound recipe templates.

-   parameters:

    Named list of public study settings. Base vectors, lists, Dates and
    language-2 declarations are supported; data frames are not.

-   name:

    Optional study label.

-   bundle:

    A bundle returned by `recipe_study_bundle()` or load.

-   file:

    A local JSON file path.

-   version_check:

    How to handle installed version/definition mismatches: `"error"`
    (default) or `"warn"`.

</div>

<div class="section level2">

## Value

Constructor/load: an `omop_study_bundle` with `recipes`, `templates`,
`parameters` and `manifest`. Save: file invisibly.

</div>

<div class="section level2">

## Details

Loading checks the file and individual recipe SHA-256 digests, the
bundle format, client version, available library versions/definition
checksums, and the recompiled plan digest of each fully bound recipe.
Unbound templates retain their parameters and have an artifact digest
only. Version mismatches stop by default; `version_check = "warn"`
permits explicit inspection with another installed version, but never
bypasses integrity checks. Checksums detect corruption, not a malicious
author who recomputes them. No code is sourced and no recipe is executed
on load.

</div>

<div class="section level2">

## Examples

<div class="sourceCode">

``` r
template <- recipe_library_instantiate("demographics.baseline")
r <- recipe_bind(template, index = omop_event("visit_occurrence", 9201))
study <- recipe_study_bundle(list(baseline = r), list(baseline = template),
  parameters = list(index_concept = 9201L), name = "Baseline study")
path <- tempfile(fileext = ".json")
recipe_study_save(study, path)
restored <- recipe_study_load(path)
unlink(path)
```

</div>

</div>

</div>
