<div id="main" class="col-md-9" role="main">

# Cost rows linked to an event

<div class="ref-description section level2">

An event source whose rows are the `cost` rows linked to the rows of a
table event (through the reviewed event-domain mapping). Its value is
the one declared amount `field`; amounts are never summed across
currencies (a source mixing currencies is refused unless `currency`
restricts it).

</div>

<div class="section level2">

## Usage

<div class="sourceCode">

``` r
omop_cost(
  event,
  field = "total_cost",
  currency = NULL,
  cost_type = NULL,
  where = NULL,
  name = NULL,
  on_missing_table = "error"
)
```

</div>

</div>

<div class="section level2">

## Arguments

-   event:

    A table `omop_event` (or its name).

-   field:

    One cost amount column.

-   currency:

    Optional currency concept ID.

-   cost_type:

    Optional cost type concept IDs.

-   where:

    Optional row predicate over the cost rows.

-   name:

    Event name.

-   on_missing_table:

    `"error"` or `"unavailable"`.

</div>

<div class="section level2">

## Value

An `omop_event` object (adapter kind `cost`).

</div>

</div>
