<div id="main" class="col-md-9" role="main">

# Concept sets of a recipe; OHDSI concept-set exchange

<div class="ref-description section level2">

`recipe_concept_sets()` lists the recipe's registry concept sets.
`recipe_export_concept_sets()` writes them as OHDSI (ATLAS) concept-set
expressions; `recipe_import_concept_sets()` reads such expressions into
the registry. Items must share their descendant/mapped flags; excluded
items become the set's `exclude` (exact IDs, or a set with descendants
when the excluded items include descendants). A nested exclusion (an
excluded set with its own exclusion) has no OHDSI form and is refused on
export rather than flattened.

</div>

<div class="section level2">

## Usage

<div class="sourceCode">

``` r
recipe_concept_sets(recipe)

recipe_export_concept_sets(recipe, file = NULL)

recipe_import_concept_sets(recipe, x)
```

</div>

</div>

<div class="section level2">

## Arguments

-   recipe:

    An `omop_recipe`.

-   file:

    Optional path; `NULL` returns the JSON string.

-   x:

    A JSON string or file with one concept-set expression
    (`list(items = ...)`), a named list of them, or an ATLAS
    `ConceptSets` array (elements with `name` and `expression`). Concept
    IDs must be scalar integral JSON numbers in 0..2147483647. Present
    flags must be scalar Booleans; omitted means false and null is
    invalid. Duplicate object keys and unsupported item fields are
    refused before include/exclude partitioning.

</div>

<div class="section level2">

## Value

A named list of `omop_concept_set` objects, a JSON string, or the
modified recipe.

</div>

</div>
