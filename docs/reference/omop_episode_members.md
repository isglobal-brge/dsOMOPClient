<div id="main" class="col-md-9" role="main">

# Events linked to oncology/treatment episodes

<div class="ref-description section level2">

An event source whose rows are the events linked to the episodes of
`episode` (an `omop_event("episode", ...)`) through `episode_event`,
using the package's reviewed field-concept mapping. The same event
linked to two episodes yields two rows.

</div>

<div class="section level2">

## Usage

<div class="sourceCode">

``` r
omop_episode_members(
  episode,
  tables = NULL,
  where = NULL,
  name = NULL,
  on_missing_table = "error"
)
```

</div>

</div>

<div class="section level2">

## Arguments

-   episode:

    An `omop_event` over the `episode` table (or its name).

-   tables:

    Optional member tables to keep (default: every mapped table).

-   where:

    Optional row predicate over the member rows.

-   name:

    Event name.

-   on_missing_table:

    `"error"` or `"unavailable"`.

</div>

<div class="section level2">

## Value

An `omop_event` object (adapter kind `episode_members`).

</div>

</div>
