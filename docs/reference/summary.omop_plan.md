<div id="main" class="col-md-9" role="main">

# Summarise an extraction plan

<div class="ref-description section level2">

Produces a compact, human-readable overview of an `omop_plan`: the
cohort it targets, one row per configured output (type, name, and key
parameters), and the plan-wide disclosure options. This is the headless
equivalent of inspecting a plan interactively.

</div>

<div class="section level2">

## Usage

<div class="sourceCode">

``` r
# S3 method for class 'omop_plan'
summary(object, ...)
```

</div>

</div>

<div class="section level2">

## Arguments

-   object:

    An `omop_plan` object.

-   ...:

    Additional arguments (ignored).

</div>

<div class="section level2">

## Value

Invisibly, a data frame with one row per output (columns `type`, `name`,
`detail`); printed as a formatted summary as a side effect.

</div>

<div class="section level2">

## Examples

<div class="sourceCode">

``` r
if (FALSE) { # \dontrun{
plan <- ds.omop.plan()
plan <- ds.omop.plan.baseline(plan)
summary(plan)
} # }
```

</div>

</div>

</div>
