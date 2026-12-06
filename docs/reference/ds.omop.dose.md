<div id="main" class="col-md-9" role="main">

# Derive cumulative and average daily ingredient doses on the server

<div class="ref-description section level2">

Joins `drug_exposure` to `drug_strength`. Fixed amounts multiply
quantity by amount; quantified packs and actuations multiply quantity by
numerator. For unquantified concentrations, OMOP quantities are mL or g
and are converted to the denominator unit. A supplied `quantity_unit`
instead treats quantity as that physical amount and divides by the
stated denominator value (or one when absent). It is appropriate only
for a scope consisting of divisible products. Mass is normalised to mg,
volume to mL, activity to IU and molar amounts to mmol; different
dimensions are not added.

</div>

<div class="section level2">

## Usage

<div class="sourceCode">

``` r
ds.omop.dose(
  start_date = NULL,
  end_date = NULL,
  ddd_reference = NULL,
  quantity_unit = "omop",
  ...
)
```

</div>

</div>

<div class="section level2">

## Arguments

-   start_date, end_date:

    Optional inclusive ISO dates for the exposure window.

-   ddd_reference:

    Reference from `omop_ddd_reference`, or a data frame of the same
    format. NULL computes doses without DDDs.

-   quantity_unit:

    `"omop"` (default), mg, g, mL or L.

-   ...:

    Arguments to `ds.omop.analysis.run`, including `cohort`, `tables`,
    `newobj`, `symbol`, and `datasources`.

</div>

<div class="section level2">

## Value

Assignment result identifying a protected server-side table with person,
ingredient, unit, cumulative dose, exposed days, average daily dose,
cumulative DDD and average daily DDD. No per-person values are returned.

</div>

<div class="section level2">

## Details

Recorded end dates are inclusive, with days supply used when end is
missing. Windows include carry-in exposure and prorate dose uniformly
over its recorded duration. Average daily dose divides cumulative dose
by the union of exposed days per ingredient; overlapping prescriptions
add dose but not days. There is no stockpiling assumption. Missing
duration leaves the daily dose missing. Missing quantity, unsupported
strength/unit (including percent or time-release rates), conflicting
strength rows or mixed dimensions leave totals missing. DDD totals sum
route-matched dose/reference ratios; any missing match makes the
person's ingredient DDD total missing.

</div>

<div class="section level2">

## References

<https://ohdsi.github.io/CommonDataModel/drug_dose.html>

</div>

<div class="section level2">

## Examples

<div class="sourceCode">

``` r
if (FALSE) { # \dontrun{
# Two 10-day prescriptions, 20 and 10 tablets of 500 mg, overlap by 5 days:
# cumulative dose = 15000 mg; exposed days = 15; daily dose = 1000 mg/day.
ds.omop.dose(start_date = "2020-01-01", end_date = "2020-01-31",
             newobj = "doses")
} # }
```

</div>

</div>

</div>
