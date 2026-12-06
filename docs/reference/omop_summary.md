<div id="main" class="col-md-9" role="main">

# Describe a summary of a private OMOP table

<div class="ref-description section level2">

Repeated records may be reduced per person before aggregation.
Histograms withhold the whole table if a nonzero cell has insufficient
person support. Numerical summaries use dsBase's nfilter.tab and fixed
quantile probabilities.

</div>

<div class="section level2">

## Usage

<div class="sourceCode">

``` r
omop_summary(
  statistic,
  variable = NULL,
  levels = NULL,
  breaks = NULL,
  lower = NULL,
  upper = NULL,
  positive = NULL,
  reducer = NULL,
  order_by = NULL,
  denominator = "all_persons",
  method = "smallCellsRule",
  k = 3L,
  noise = 0.25,
  bins = 10L,
  probs = NULL
)
```

</div>

</div>

<div class="section level2">

## Arguments

-   statistic:

    One of count, record_count, categorical_histogram,
    numeric_histogram, distinct, mean, quantiles, range or binary_rate.
    Range uses dsBase::rangeDS under datashield.seed; extreme dates are
    closed.

-   variable:

    Column to summarize; identifiers cannot be summary values.

-   levels:

    Requested categorical labels.

-   breaks:

    Numeric, Date or UTC datetime histogram boundaries.

-   lower, upper:

    Optional clipping bounds for the mean estimand.

-   positive:

    Values counted as positive in a binary rate.

-   reducer:

    Longitudinal reducer: presence, records, mean, median, min, max,
    mode, first, last, any or all, as appropriate for the statistic.

-   order_by:

    Ordering column for first/last reducers.

-   denominator:

    Binary denominator: all_persons or nonmissing.

-   method:

    dsBase histogram method: smallCellsRule, deterministic or
    probabilistic.

-   k:

    Neighbour count for deterministic anonymisation (default 3).

-   noise:

    Probabilistic noise variance multiplier (default 0.25).

-   bins:

    Number of histogram bins (default 10).

-   probs:

    Subset of dsBase's fixed probabilities: 0.05, 0.10, 0.25, 0.50,
    0.75, 0.90 and 0.95. NULL requests all seven.

</div>

<div class="section level2">

## Value

An omop_summary specification.

</div>

</div>
