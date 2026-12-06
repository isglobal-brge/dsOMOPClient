<div id="main" class="col-md-9" role="main">

# Print method for extraction plans

<div class="ref-description section level2">

Displays a human-readable summary of an `omop_plan` including the cohort
definition, all configured outputs with their types and key parameters,
and plan-wide options.

</div>

<div class="section level2">

## Usage

<div class="sourceCode">

``` r
# S3 method for class 'omop_plan'
print(x, ...)
```

</div>

</div>

<div class="section level2">

## Arguments

-   x:

    An `omop_plan` object.

-   ...:

    Additional arguments (ignored).

</div>

<div class="section level2">

## Value

Invisible `x`, for use in pipelines.

</div>

<div class="section level2">

## Examples

<div class="sourceCode">

``` r
if (FALSE) { # \dontrun{
plan <- ds.omop.plan()
plan <- ds.omop.plan.baseline(plan)
print(plan)
} # }
```

</div>

</div>

</div>
