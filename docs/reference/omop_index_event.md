<div id="main" class="col-md-9" role="main">

# Define the OMOP event that anchors a longitudinal population

<div class="ref-description section level2">

An index event is deliberately distinct from an inclusion filter. Every
matching source row is a candidate cohort episode; `primary_limit`
selects the first, last, or all candidates per person before the
population's index-relative filters are evaluated (the ordering used by
OHDSI Circe).

</div>

<div class="section level2">

## Usage

<div class="sourceCode">

``` r
omop_index_event(
  concept_id = NULL,
  table,
  concept_name = NULL,
  primary_limit = c("first", "last", "all"),
  include_descendants = FALSE,
  include_mapped = FALSE,
  end_strategy = NULL,
  validity_policy = NULL
)
```

</div>

</div>

<div class="section level2">

## Arguments

-   concept_id:

    Integer concept ID(s), or `NULL` for any event in the selected
    table.

-   table:

    Character OMOP event table: any table with an event role record in
    the role registry (condition_occurrence, drug_exposure,
    procedure_occurrence, device_exposure, measurement, observation,
    visit_occurrence, visit_detail, observation_period, death, specimen,
    note, payer_plan_period, the era tables and, in CDM 5.4, episode).
    The server checks it against its own CDM version.

-   concept_name:

    Optional human-readable concept-set name.

-   primary_limit:

    Character; `"first"`, `"last"`, or `"all"` candidate events per
    person.

-   include_descendants, include_mapped:

    Logical concept-set expansion flags.

-   end_strategy:

    `NULL` for the OHDSI/Circe default (exit at the end of the unique
    observation period covering the index), or the transport-safe OHDSI
    DateOffset shape
    `list(DateOffset = list(DateField = "StartDate"|"EndDate", Offset = <integer>))`.
    Use `EndDate` with offset zero to select the physical event end
    (capped at observation-period end, as in Circe).

-   validity_policy:

    NULL for native semantics, or `"ohdsi-import-1"` for the
    server-enforced imported-vocabulary validity contract.

</div>

<div class="section level2">

## Value

An `omop_index_event` object.

</div>

</div>
