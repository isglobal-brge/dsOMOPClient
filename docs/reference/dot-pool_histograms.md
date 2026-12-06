<div id="main" class="col-md-9" role="main">

# Pool histograms by bin-wise sum

<div class="ref-description section level2">

Bins are matched by their edges (`bin_start`, `bin_end`), the way date
counts are matched by period: servers drop suppressed bins, so positions
differ between sites. A bin absent or suppressed on a server is unknown
there, never zero. Servers whose bins overlap other servers' bins
without matching them use different edges and cannot be pooled.

</div>

<div class="section level2">

## Usage

<div class="sourceCode">

``` r
.pool_histograms(per_site_histograms, policy = "strict")
```

</div>

</div>

<div class="section level2">

## Arguments

-   per_site_histograms:

    Named list of histogram data frames (each with bin_start, bin_end,
    count, suppressed)

-   policy:

    Character; pooling policy

</div>

<div class="section level2">

## Value

List with $result (data.frame) and $warnings

</div>

</div>
