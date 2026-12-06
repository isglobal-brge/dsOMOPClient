<div id="main" class="col-md-9" role="main">

# Create a CHA2DS2-VASc score variable

<div class="ref-description section level2">

Produces a derived variable computing the CHA2DS2-VASc stroke risk score
(7 categories for atrial fibrillation).

</div>

<div class="section level2">

## Usage

<div class="sourceCode">

``` r
omop_variable_chadsvasc(name = "chadsvasc", reference_date = NULL)
```

</div>

</div>

<div class="section level2">

## Arguments

-   name:

    Character; output column name (default `"chadsvasc"`).

-   reference_date:

    Date or `NULL`; date for the age component. When omitted, today's
    date is recorded at construction time.

</div>

<div class="section level2">

## Value

An `omop_variable` with `format = "chadsvasc"`.

</div>

</div>
