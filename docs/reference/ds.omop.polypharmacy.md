# Count distinct treatments exposed in a window on the server

Counts distinct RxNorm ingredients (including every ingredient in a
combination product), or ATC ancestors at the requested level, across
any exposure overlapping the inclusive window. This is window
prevalence, not maximum simultaneous treatment. Recorded end dates take
precedence over days supply; when both are missing a record covers its
start day. Unmapped drugs are excluded from ingredient/class counts.
Persons without mapped exposure receive zero. Repeated prescriptions
never inflate the count.

## Usage

``` r
ds.omop.polypharmacy(
  start_date = NULL,
  end_date = NULL,
  grouping = "ingredient",
  atc_level = 4L,
  ...
)
```

## Arguments

  - start\_date, end\_date:
    
    Optional inclusive ISO dates for the exposure window.

  - grouping:
    
    `"ingredient"` or `"atc"`.

  - atc\_level:
    
    ATC level 1 through 5, default 4, using the site's vocabulary.

  - ...:
    
    Arguments to `ds.omop.analysis.run`, including `cohort`, `tables`,
    `newobj`, `symbol`, and `datasources`.

## Value

Assignment result for server-side person, `n_treatments` and
`polypharmacy` (0-4, 5-9, 10+) columns.

## Examples

``` r
if (FALSE) { # \dontrun{
# Six prescriptions containing five distinct ingredients yield 5 and "5-9".
ds.omop.polypharmacy("2020-01-01", "2020-01-31", newobj = "medicines")
} # }
```
