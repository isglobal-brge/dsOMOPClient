<div id="main" class="col-md-9" role="main">

# Release protected treatment-era pathway counts

<div class="ref-description section level2">

Builds ingredient or ATC eras per person, merging consecutive exposures
of the same treatment across at most `gap_days` uncovered days. Closed
date intervals follow `ds.omop.polypharmacy`. Overlapping eras form
sorted combinations (`11+12`); uncovered internal intervals become
`gap`; consecutive identical states collapse. The complete sequence is
counted once per distinct person. People without mapped exposure
contribute no path. Counts pass the existing minimum-person and
count-small-cell suppression gate. Rare complete sequences pool into
`other`, which must also pass the gate. No individual sequence or rare
sequence label is released or assigned.

</div>

<div class="section level2">

## Usage

<div class="sourceCode">

``` r
ds.omop.treatment_pathways(
  start_date = NULL,
  end_date = NULL,
  grouping = "ingredient",
  atc_level = 4L,
  gap_days = 0L,
  ...
)
```

</div>

</div>

<div class="section level2">

## Arguments

-   start_date, end_date:

    Optional inclusive ISO dates for the exposure window.

-   grouping:

    `"ingredient"` or `"atc"`.

-   atc_level:

    ATC level 1 through 5, default 4, using the site's vocabulary.

-   gap_days:

    Non-negative number of uncovered days allowed within an era.

-   ...:

    Arguments to `ds.omop.analysis.run`, including `cohort`, `tables`,
    `newobj`, `symbol`, and `datasources`.

</div>

<div class="section level2">

## Value

Protected aggregate analysis result, with pathway and person count.

</div>

<div class="section level2">

## Details

This implements TreatmentPatterns-style era/gap/combination semantics
with one-day minimum overlap; it does not claim parity with all upstream
switching, combination-window or minimum-duration options.

</div>

<div class="section level2">

## References

<https://darwin-eu.github.io/TreatmentPatterns/articles/ComputingTreatmentPathways.html>

</div>

<div class="section level2">

## Examples

<div class="sourceCode">

``` r
if (FALSE) { # \dontrun{
# A on days 1-5 and 8-10, B on 3-6 -> A > A+B > B > gap > A.
ds.omop.treatment_pathways("2020-01-01", "2020-12-31", gap_days = 0)
} # }
```

</div>

</div>

</div>
