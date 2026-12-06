<div id="main" class="col-md-9" role="main">

# Create a followup duration variable

<div class="ref-description section level2">

Produces a derived variable computing days from a reference date
(default fixed reference date to observation end. When omitted, today's
date is recorded in the variable specification at construction time.
With multiple spells, the unique period containing the reference date is
selected.

</div>

<div class="section level2">

## Usage

<div class="sourceCode">

``` r
omop_variable_followup(name = "followup", reference_date = NULL)
```

</div>

</div>

<div class="section level2">

## Arguments

-   name:

    Character; output column name (default `"followup"`).

-   reference_date:

    Date or `NULL`; explicit reference date.

</div>

<div class="section level2">

## Value

An `omop_variable` with `format = "followup"`.

</div>

</div>
