<div id="main" class="col-md-9" role="main">

# Discover and instantiate the installed recipe library

<div class="ref-description section level2">

The 24 versioned templates produce ordinary language-2 recipes.
Discovery and binding are local: no sites are contacted and no rows are
retrieved. Required parameters have NULL defaults and remain unbound
until supplied through `recipe_bind()`. Plan emission resolves defaults
and refuses missing required inputs. Clinical concept definitions are
study inputs, never inferred from site data.

</div>

<div class="section level2">

## Usage

<div class="sourceCode">

``` r
recipe_library_list(
  category = NULL,
  query = NULL,
  versions = c("recommended", "all")
)

recipe_library_instantiate(id, version = NULL, ...)

recipe_library_describe(id, version = NULL)
```

</div>

</div>

<div class="section level2">

## Arguments

-   category:

    Exact category or vector of categories; NULL selects all.

-   query:

    Case-insensitive literal substring of ID, title, summary or tags.

-   versions:

    `"recommended"` or `"all"` installed versions.

-   id:

    Exact catalogue ID, with no fuzzy matching.

-   version:

    Exact template version; NULL selects the installed recommendation.

-   ...:

    Named parameter bindings, passed to `recipe_bind()`.

</div>

<div class="section level2">

## Value

`list`: a data frame ordered by category, ID and version; `describe`: an
inspectable description list; `instantiate`: a fresh `omop_recipe`.

</div>

<div class="section level2">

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

</div>

<div class="section level2">

## Examples

<div class="sourceCode">

``` r
recipe_library_list(category = "demographics")
#>                         id template_version       title     category
#> 1    demographics.baseline            1.1.0    Baseline demographics
#> 2 demographics.death_cause            1.1.0 Death cause demographics
#>                                                                                                                                                                                                                                                                                        summary
#> 1 Assign one baseline row per selected index episode, containing annual age, recorded demographic categories and the number of observed days in the preceding lookback window. Missing demographic information stays missing; a short observed history does not by itself exclude the episode.
#> 2             Assign whether death was recorded from index through the horizon, its first recorded day offset, and that row's coded cause. Missing or unspecified cause is not evidence of a different cause. No cause-of-death hierarchy or underlying-versus-contributing cause is inferred.
#>   language_version min_client_version      status required_parameters
#> 1                2            2.10.11 recommended               index
#> 2                2            2.10.11 recommended               index
#>   output_names
#> 1     baseline
#> 2  death_cause
recipe_library_list(query = "survival")
#>                          id template_version            title category
#> 1   survival.competing_risk            1.0.0   Competing risk survival
#> 2      survival.first_event            1.0.0      First event survival
#> 3 survival.recurrent_events            1.0.0 Recurrent events survival
#>                                                                                                                                                                                                                                                                                                                                                   summary
#> 1                                                                                    Assign the first of two declared outcomes, retaining the selected cause. Same-day causes follow declared A-before-B priority. Later causes are not retained in this format. To model death as a competing event, supply it explicitly as one of the outcome sources.
#> 2 Assign elapsed time to the first qualifying event during the inclusive risk window, capped by death and observation end. Prior outcomes are excluded relative to effective entry. Single-row follow-up stops on the last observed day before a gap; events in unobserved gaps do not count. Zero elapsed days is possible when entry and exit coincide.
#> 3                                                                    Assign recurrent event rows and their risk-set intervals, including explicit event-free episodes. Event separation and same-day priority use the existing recurrent-event rules. This recipe does not fit a recurrent-event model or interpret event numbers as independent persons.
#>   language_version min_client_version      status required_parameters
#> 1                2            2.10.11 recommended        index, o....
#> 2                2            2.10.11 recommended        index, o....
#> 3                2            2.10.11 recommended        index, o....
#>   output_names
#> 1 competin....
#> 2     survival
#> 3    recurrent
recipe_library_describe("demographics.baseline")
#> demographics.baseline / 1.1.0
#> Assign one baseline row per selected index episode, containing annual age, recorded demographic categories and the number of observed days in the preceding lookback window. Missing demographic information stays missing; a short observed history does not by itself exclude the episode.
#>
#> Required inputs: index
#> Defaults:
#>   select = "first_eligible"
#>   lookback = 365L
#> Publishes: baseline
#> Inspect $documentation and $shared_semantics for policies,
#> $expanded_template for the recipe, and $output_schema for columns.
r <- recipe_library_instantiate("demographics.baseline",
  index = omop_event("visit_occurrence", 9201))
recipe_to_plan(r, version = 2L)
#> omop_plan (language 2.0)
#>   events: visit_occurrence_9201
#>   populations: study
#>   variables: age, sex, race, ethnicity, prior_observed_days
#>   outputs: baseline
#>   publish: baseline
```

</div>

</div>

</div>
