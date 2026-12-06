<div id="main" class="col-md-9" role="main">

# Convert one recipe population's filter list into Circe building blocks

<div class="ref-description section level2">

Splits the population's flat criteria into an ObservationWindow (from
prior_observation / followup), demographic criteria, and occurrence/
measurement criteria for InclusionRules. The PrimaryCriteria comes only
from an explicit `omop_index_event`; inclusion filters are never
promoted. OR `omop_filter_group`s become nested Circe CriteriaGroups
(Type ANY). Unsupported filter types fail closed.

</div>

<div class="section level2">

## Usage

<div class="sourceCode">

``` r
.circe_from_population(pop, sets)
```

</div>

</div>

</div>
