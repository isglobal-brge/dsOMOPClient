<div id="main" class="col-md-9" role="main">

# Define a concept set

<div class="ref-description section level2">

A concept set is a list of OMOP concept IDs with optional vocabulary
expansion. Resolution order: `concepts`, plus their descendants
(`concept_ancestor`) when `descendants = TRUE`, plus the concepts that
map to the set (`'Maps to'`) when `mapped = TRUE`, minus the expansion
of `exclude`. An object-valued `exclude` is expanded with its own flags;
a bare vector means exact IDs. A specified set that resolves to nothing
matches no row (it never means "all concepts").

</div>

<div class="section level2">

## Usage

<div class="sourceCode">

``` r
omop_concept_set(
  concepts,
  descendants = FALSE,
  mapped = FALSE,
  exclude = NULL,
  name = NULL,
  validity_policy = NULL
)
```

</div>

</div>

<div class="section level2">

## Arguments

-   concepts:

    Integer vector of concept IDs (may be empty: a set that matches
    nothing).

-   descendants:

    Logical; include descendants.

-   mapped:

    Logical; include source concepts that map to the set.

-   exclude:

    `NULL`, an integer vector of exact concept IDs, or an unnamed
    `omop_concept_set()` expanded with its own flags.

-   name:

    Optional registry name.

-   validity_policy:

    NULL retains native semantics. The versioned `"ohdsi-import-1"`
    policy requires valid explicit vocabulary records and excludes
    invalid expanded records; OHDSI importers select it explicitly.

</div>

<div class="section level2">

## Value

An `omop_concept_set` object.

</div>

<div class="section level2">

## Details

A named concept set is registered in the plan's `concept_sets` and
referenced by name; an unnamed one stays inline in the event that uses
it.

</div>

<div class="section level2">

## See also

<div class="dont-index">

`omop_event`, `omop_recipe`

</div>

</div>

<div class="section level2">

## Examples

<div class="sourceCode">

``` r
t2dm <- omop_concept_set(201826, descendants = TRUE, name = "t2dm")
```

</div>

</div>

</div>
