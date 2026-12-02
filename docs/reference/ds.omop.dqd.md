# Run protected DataQualityDashboard-style checks

Uses the existing analysis endpoint with pinned DQD 5.4 check IDs and
thresholds. Inspect the available selectors with
`ds.omop.analysis.get("dsomop:dqd.checks")`. Counts are banded and
require the server's minimum distinct-person support in both the
violating and complementary groups. Percent bounds and threshold
decisions are computed from those bands. Suppressed checks have no
counts, percentages or decision. Structural table/field presence is
metadata. Missing schema and checks without a person basis are
explicitly marked. Individual failures and local source values never
leave the server. Results remain separate by site.

## Usage

``` r
ds.omop.dqd(
  check_id = "all",
  table = "all",
  check = "all",
  symbol = "omop",
  conns = NULL
)
```

## Arguments

  - check\_id:
    
    One pinned DQD ID, or `"all"`.

  - table:
    
    One lower-case CDM table, or `"all"`.

  - check:
    
    One DQD check name (for example `"isRequired"`), or `"all"`.

  - symbol:
    
    CDM handle symbol.

  - conns:
    
    DataSHIELD connections.

## Value

A `dsomop_result` containing protected per-site check results.
