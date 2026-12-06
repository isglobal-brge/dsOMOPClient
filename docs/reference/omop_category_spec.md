<div id="main" class="col-md-9" role="main">

# Category identity, ordering and presentation

<div class="ref-description section level2">

These declarations use public typed keys, never factor storage codes or
observed category discovery. Explicit variable fields override recipe
defaults. Nested declarations are replaced atomically. Values remain on
the server and existing metadata and publication policies still apply.

</div>

<div class="section level2">

## Usage

<div class="sourceCode">

``` r
omop_category_spec(
  levels = NULL,
  order = NULL,
  ordered = NULL,
  reference = NULL,
  recode = NULL,
  rollup = NULL,
  label_style = NULL,
  language = NULL,
  missing = NULL,
  binary = NULL
)

omop_category(variable, category_spec = NULL, broadcast = NULL)

omop_category_order(keys = NULL, metadata = NULL)

omop_category_recode(
  map,
  levels,
  labels = NULL,
  ordered = FALSE,
  unmatched = "keep"
)

omop_category_rollup(
  kind,
  level = NULL,
  ancestors = NULL,
  separation = NULL,
  distance = "min",
  vocabulary = NULL,
  domain = NULL,
  multiple = "error",
  priority = NULL,
  unmatched = "keep"
)

omop_category_language(language_concept_id)

omop_category_missing(
  na = "keep",
  unknown = "keep",
  labels = c(missing = "Missing", unknown = "Unknown")
)

omop_category_binary(as = "integer", labels = c("no", "yes"))
```

</div>

</div>

<div class="section level2">

## Arguments

-   levels:

    Complete declared category keys, including unused categories. For a
    concept column, `omop_concept_levels()` builds them from the public
    vocabulary; declared levels need no discovery, so no factor-level
    limit applies to them.

-   order:

    An order declaration.

-   ordered:

    Whether the resulting factor is ordered.

-   reference:

    Treatment reference key; independent of display order.

-   recode:

    A finite nominal recode declaration.

-   rollup:

    A vocabulary-only hierarchy declaration.

-   label_style:

    name, code, code_name, vocabulary_code or source_code.

-   language:

    A language declaration, or en for English fallback.

-   missing:

    A missing/unknown declaration.

-   binary:

    A semantic flag representation declaration.

-   variable:

    An existing typed variable declaration.

-   category_spec:

    A category specification.

-   broadcast:

    Explicit scalar broadcast, or NULL to preserve the input.

-   keys:

    Unique canonical category keys.

-   metadata:

    identity, producer, or public id/version/sha256/keys metadata.

-   map:

    Named vector mapping input keys to nominal category keys.

-   labels:

    Public labels, in declared order.

-   unmatched:

    keep or missing for unmapped inputs.

-   kind:

    none, atc, icd10, snomed or ancestors.

-   level:

    ATC class 1..5, or ICD10 chapter/block.

-   ancestors:

    Public ancestor concept keys.

-   separation:

    Exact nonnegative hierarchy separation.

-   distance:

    min or max separation, only with separation.

-   vocabulary:

    Explicit vocabulary for ICD10 or named ancestors.

-   domain:

    Public input concept keys.

-   multiple:

    error, priority or all for ambiguous targets.

-   priority:

    Complete public target priority order.

-   language_concept_id:

    Positive vocabulary language concept ID.

-   na:

    keep or level for ordinary available missing values.

-   unknown:

    keep, level or missing for concept zero.

-   as:

    integer, logical or factor for semantic flags.

</div>

<div class="section level2">

## Value

A closed category declaration or a copy of a variable.

</div>

</div>
