<div id="main" class="col-md-9" role="main">

# Summarize an assigned OMOP table

<div class="ref-description section level2">

Use recipe_execute() or ds.omop.plan.execute() to prepare the table. The
server applies distinct-person support, small-cell suppression and
distribution floors. Suppressed groups stay unavailable in combined
results. Numeric histograms without public breaks use dsBase's two-pass
method to establish common boundaries before combining the released
bins.

</div>

<div class="section level2">

## Usage

<div class="sourceCode">

``` r
ds.omop.table.summary(x, summary, datasources = NULL, type = "both")
```

</div>

</div>

<div class="section level2">

## Arguments

-   x:

    Shared server symbol of an assigned OMOP table.

-   summary:

    Specification made by omop_summary().

-   datasources:

    Named DataSHIELD connections.

-   type:

    Result view: both, split or combine.

</div>

<div class="section level2">

## Value

A dsomop_result of per-site and compatible combined summaries.

</div>

</div>
