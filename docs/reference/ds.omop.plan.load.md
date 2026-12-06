<div id="main" class="col-md-9" role="main">

# Load an extraction plan from JSON or YAML

<div class="ref-description section level2">

Reconstructs an `omop_plan` previously written by `ds.omop.plan.save`.
The parser is selected from the file extension (`.json` via jsonlite;
`.yaml`/`.yml` via yaml). Atomic vectors and integer concept/offset
fields are restored so the returned plan is accepted unchanged by
`ds.omop.plan.execute` and produces an identical execution.

</div>

<div class="section level2">

## Usage

<div class="sourceCode">

``` r
ds.omop.plan.load(file)
```

</div>

</div>

<div class="section level2">

## Arguments

-   file:

    Character; source path ending in `.json`, `.yml`, or `.yaml`.

</div>

<div class="section level2">

## Value

An `omop_plan` object.

</div>

<div class="section level2">

## See also

<div class="dont-index">

`ds.omop.plan.save`, `ds.omop.plan.execute`

</div>

</div>

<div class="section level2">

## Examples

<div class="sourceCode">

``` r
if (FALSE) { # \dontrun{
plan <- ds.omop.plan.load("extraction.json")
ds.omop.plan.execute(plan, out = "D")
} # }
```

</div>

</div>

</div>
