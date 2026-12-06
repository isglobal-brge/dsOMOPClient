<div id="main" class="col-md-9" role="main">

# Load OHDSI PhenotypeLibrary definitions as a recipe

<div class="ref-description section level2">

Reads cohort definitions by their stable PhenotypeLibrary IDs and passes
every definition through `recipe_import_circe()`. The returned recipe
has one membership output per cohort. Loading is local and does not
execute a study.

</div>

<div class="section level2">

## Usage

<div class="sourceCode">

``` r
recipe_load_phenotype(cohort_ids, source = NULL, prefix = "pl")
```

</div>

</div>

<div class="section level2">

## Arguments

-   cohort_ids:

    One or more positive PhenotypeLibrary cohort IDs.

-   source:

    NULL for the installed package, or a pinned local directory.

-   prefix:

    Prefix for population and output names; defaults to `pl`.

</div>

<div class="section level2">

## Value

An editable `omop_recipe`. Cohort 304 has output `pl_304`.

</div>

<div class="section level2">

## Details

With `source = NULL`, the installed PhenotypeLibrary package supplies
`Cohorts.csv` and `cohorts/<id>.json`; its R code and SQL are not run.
Alternatively, supply a pinned local directory containing `<id>.json`
and `manifest.json`. The manifest must name repository
`OHDSI/PhenotypeLibrary`, a full 40-character commit, a
`package_version`, and a `fixtures` array containing `id`, `name`, and
the file's `sha256` for each definition. File hashes are checked before
import. Hashes provide integrity, not source authentication.

SQL-only definitions and unsupported Circe clauses produce explicit
errors; no definition is weakened. Install PhenotypeLibrary to access
its complete catalogue, or use a pinned directory for reproducible
offline studies. Source version, commit where available, and definition
hashes are retained in `recipe$meta$phenotype_library`.

</div>

<div class="section level2">

## See also

<div class="dont-index">

`recipe_import_circe`, `recipe_execute`

</div>

</div>

<div class="section level2">

## Examples

<div class="sourceCode">

``` r
if (FALSE) { # \dontrun{
recipe <- recipe_load_phenotype(304)
recipe_execute(recipe)
} # }
```

</div>

</div>

</div>
