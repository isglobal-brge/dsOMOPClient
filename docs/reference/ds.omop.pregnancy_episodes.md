<div id="main" class="col-md-9" role="main">

# Create outcome-anchored HIP pregnancy episodes on the server

<div class="ref-description section level2">

Uses the published Hierarchy-based Inference of Pregnancy (HIP) outcome
hierarchy, outcome spacing and gestational evidence. The maintained
PregnancyIdentifier implementation and its reference concept sets are
pinned in the server package; gestation-only pregnancies are excluded
from this outcome-anchored route. Default eligibility is recorded female
sex and age 15 through 55 at each evidence event. Missing birth
month/day uses January/1. The date window restricts evidence events
before inference; an inferred start can precede `start_date`.
Inconsistent outcome anchors may become PREG.

</div>

<div class="section level2">

## Usage

<div class="sourceCode">

``` r
ds.omop.pregnancy_episodes(
  start_date = NULL,
  end_date = NULL,
  min_age = 15L,
  max_age = 55L,
  as_cohort = FALSE,
  outcome = "all",
  ...
)

omop_pregnancy_source(
  start_date = NULL,
  end_date = NULL,
  min_age = 15L,
  max_age = 55L,
  outcome = "all"
)
```

</div>

</div>

<div class="section level2">

## Arguments

-   start_date, end_date:

    Optional inclusive ISO dates for the exposure window.

-   min_age, max_age:

    Inclusive ages at evidence events.

-   as_cohort:

    Create a temporary population cohort instead of assigning
    covariates.

-   outcome:

    Optional outcome category (LB, SB, SA, AB, ECT, DELIV or PREG);
    `"all"` keeps every outcome. Applied after episode inference.

-   ...:

    For covariates, arguments to `ds.omop.analysis.run`; for a cohort,
    arguments to `ds.omop.cohort.create`.

</div>

<div class="section level2">

## Value

Assignment result or a temporary cohort handle.
`omop_pregnancy_source()` returns a declarative index source. No person
episodes are returned to the analyst.

</div>

<div class="section level2">

## Details

`as_cohort = TRUE` creates a temporary cohort for population scoping.
Use `omop_pregnancy_source()` within `omop_index()` to index a recipe
directly on inferred pregnancy start/end dates. Otherwise an assigned
table includes episode start/end, outcome and episode number for
covariate use. Date presentation follows the existing assignment policy
(default removal; use `date_handling = "relative"` for offsets).
Absolute dates used for inference and indexing remain private.

</div>

<div class="section level2">

## References

<https://darwin-eu.github.io/PregnancyIdentifier/articles/hip.html>
<https://github.com/jonessarae/n3c_pregnancy_cohort>

</div>

<div class="section level2">

## Examples

<div class="sourceCode">

``` r
if (FALSE) { # \dontrun{
pregnancies <- ds.omop.pregnancy_episodes(as_cohort = TRUE)
# Use pregnancies as the cohort in subsequent analyses.
ds.omop.polypharmacy(cohort = pregnancies, newobj = "pregnancy_medicines")
ds.omop.pregnancy_episodes(date_handling = "relative", newobj = "pregnancy_covariates")
# A 30-week record on day 210 and live birth on day 280 anchor days 0-280.
recipe <- omop_recipe(
  populations = omop_population("pregnancies", index = omop_index(
    omop_pregnancy_source(outcome = "LB"), select = "all",
    end = omop_end("interval_end"))),
  variables = list(age = omop_age()),
  outputs = omop_output("baseline", rows = "pregnancies", variables = "age"))
recipe_execute(recipe)
} # }
```

</div>

</div>

</div>
