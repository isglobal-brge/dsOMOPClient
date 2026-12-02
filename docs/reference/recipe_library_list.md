# Discover and instantiate the installed recipe library

The 24 versioned templates produce ordinary language-2 recipes.
Discovery and binding are local: no sites are contacted and no rows are
retrieved. Required parameters have NULL defaults and remain unbound
until supplied through `recipe_bind()`. Plan emission resolves defaults
and refuses missing required inputs. Clinical concept definitions are
study inputs, never inferred from site data.

## Usage

``` r
recipe_library_list(
  category = NULL,
  query = NULL,
  versions = c("recommended", "all")
)

recipe_library_instantiate(id, version = NULL, ...)

recipe_library_describe(id, version = NULL)
```

## Arguments

  - category:
    
    Exact category or vector of categories; NULL selects all.

  - query:
    
    Case-insensitive literal substring of ID, title, summary or tags.

  - versions:
    
    `"recommended"` or `"all"` installed versions.

  - id:
    
    Exact catalogue ID, with no fuzzy matching.

  - version:
    
    Exact template version; NULL selects the installed recommendation.

  - ...:
    
    Named parameter bindings, passed to `recipe_bind()`.

## Value

`list`: a data frame ordered by category, ID and version; `describe`: an
inspectable description list; `instantiate`: a fresh `omop_recipe`.

## Details

`recipe_library_describe()` includes the complete ordinary-language
expansion, contextual constraints, fixed policies, schema documentation,
provenance and fixture reference. Numeric measurement schemas can depend
on the declared concept set and vocabulary; discovery never estimates
support. Execution uses existing capability negotiation and final
support checks, with memory output and small-site errors by default.

Metadata is preserved by recipe JSON/YAML export/import. The definition
checksum identifies the unbound artifact; the actual bound plan digest
determines execution identity. Edited recipes are customised
derivatives; their library provenance does not certify equality to a
pinned template. See the installed `recipe-library/README.md` and each
entry's README for definitions, fixed defaults, output grain,
limitations and composition.

## Examples

``` r
recipe_library_list(category = "demographics")
recipe_library_list(query = "survival")
recipe_library_describe("demographics.baseline")
r <- recipe_library_instantiate("demographics.baseline",
  index = omop_event("visit_occurrence", 9201))
recipe_to_plan(r, version = 2L)
```
