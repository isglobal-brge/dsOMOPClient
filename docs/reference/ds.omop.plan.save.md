<div id="main" class="col-md-9" role="main">

# Save an extraction plan to JSON or YAML

<div class="ref-description section level2">

Serializes an `omop_plan` to a file so it can be version-controlled,
shared, and re-run later. The on-disk format is a faithful, class-free
copy of the plan (all outputs, nested `filters$custom` and/or trees,
`concept_set`s, `time_window`s, cohort, and representation formats),
tagged with a schema version. The format is chosen from the file
extension unless given explicitly: `.json` uses jsonlite; `.yaml`/`.yml`
uses yaml. A plan reloaded with `ds.omop.plan.load` executes identically
to the original (the round-trip is lossless with respect to what is sent
to the server).

</div>

<div class="section level2">

## Usage

<div class="sourceCode">

``` r
ds.omop.plan.save(plan, file, format = NULL)
```

</div>

</div>

<div class="section level2">

## Arguments

-   plan:

    An `omop_plan` object, or a language-2 plan (`omop_plan_v2`, saved
    as its wire plan).

-   file:

    Character; destination path ending in `.json`, `.yml`, or `.yaml`.

-   format:

    Character or `NULL`; optional explicit format (`"json"` or `"yaml"`)
    overriding the extension.

</div>

<div class="section level2">

## Value

The file path, invisibly.

</div>

<div class="section level2">

## See also

<div class="dont-index">

`ds.omop.plan.load`, `ds.omop.plan.execute`

</div>

</div>

<div class="section level2">

## Examples

<div class="sourceCode">

``` r
if (FALSE) { # \dontrun{
plan <- ds.omop.plan()
plan <- ds.omop.plan.baseline(plan)
plan <- ds.omop.plan.events(plan, "conditions",
  "condition_occurrence", concept_set = c(201826))

ds.omop.plan.save(plan, "extraction.json")
ds.omop.plan.save(plan, "extraction.yaml")
} # }
```

</div>

</div>

</div>
