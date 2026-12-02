# 29\. Medicines, pregnancy episodes and attrition

**What you will learn**

Derive dose and polypharmacy privately, supply a DDD reference, read
protected treatment pathways, index pregnancy episodes and interpret
attrition counts.

**You need:** an existing localhost Opal login,
`omop.questionnaire_medicines` attached, and `conns`. This teaching
resource has 48 people, synthetic strengths and quantities, and
pregnancy evidence for its 20 recorded female participants.

## Derive dose from strength, quantity and time

All 48 people have two prescriptions of medicine **950001**, containing
ingredient **984001** at 500 mg per tablet. Twenty tablets cover January
1–10; ten tablets cover January 6–15. These invented values let us
predict the result: 15,000 mg over 15 exposed days, or 1,000 mg per
exposed day.

``` r
dose <- ds.omop.dose(start_date = "2020-01-01", end_date = "2020-01-15",
  newobj = "D_dose", datasources = conns)
```

    #> Warning: analysis catalog: some entries depend on resources not present: tables
    #> {care_site, provider, condition_era, device_exposure, cost, drug_era, payer_plan_period,
    #> location}

``` r
dsBaseClient::ds.mean("D_dose$average_daily_dose", type = "combine",
  datasources = conns)$Global.Mean
```

|                 | EstimatedMean | Nmissing | Nvalid | Ntotal |
| :-------------- | ------------: | -------: | -----: | -----: |
| studiesCombined |          1000 |        0 |     48 |     48 |

The table stays on the server, with one row per person and ingredient. A
catalogue warning about optional domains absent from this teaching
resource does not mean that this dose computation failed; read the
released result. Overlapping prescriptions add their dose; their days
are counted as a union. This calculation does not stockpile supplies.
The adherence example in
[chapter 22](https://isglobal-brge.github.io/dsOMOPClient/articles/book-22-case-drug.md)
asks a different question.

Recorded ends are inclusive. Positive whole `days_supply` can supply a
missing end. Clipping a window prorates dose uniformly over recorded
duration, including carry-in exposures. This is a declared exposure
assumption, not evidence of when tablets were taken. Missing quantity,
conflicting strengths or incompatible dimensions leave totals missing;
missing duration leaves daily values missing.

For fixed-strength products, quantity multiplies amount. For quantified
packs it multiplies the pack numerator. Unquantified concentrations
follow OMOP’s quantity convention; `quantity_unit` can instead declare
an appropriate physical amount. Inspect those conventions before
analysing mixtures of product types.

## Supply the DDD reference explicitly

A defined daily dose is a reference amount, not the prescribed dose. The
package ships no DDD index. Supply a reference you are entitled to use
and document its reference year, indication and mapping decisions in the
protocol.

The following **invented teaching value** is 0.75 g for ingredient
984001 and recorded route 0. It is not a WHO DDD value. Route 0 matches
only route 0; it is not a wildcard for any route.

``` r
reference <- omop_ddd_reference(ingredient_concept_id = 984001L,
  route_concept_id = 0L, ddd = 0.75, unit = "g")
reference
```

| ingredient\_concept\_id | route\_concept\_id |  ddd | unit |
| ----------------------: | -----------------: | ---: | :--- |
|                  984001 |                  0 | 0.75 | g    |

One row is allowed per ingredient/route pair. An equivalent data frame
has columns `ingredient_concept_id`, `route_concept_id`, `ddd` and
`unit`. Amounts must be positive, with an accepted mass, volume,
activity or molar unit.

``` r
ddd <- ds.omop.dose(start_date = "2020-01-01", end_date = "2020-01-15",
  ddd_reference = reference, newobj = "D_ddd", datasources = conns)
dsBaseClient::ds.mean("D_ddd$cumulative_ddd", type = "combine",
  datasources = conns)$Global.Mean
```

|                 | EstimatedMean | Nmissing | Nvalid | Ntotal |
| :-------------- | ------------: | -------: | -----: | -----: |
| studiesCombined |            20 |        0 |     48 |     48 |

15,000 mg / 750 mg gives 20 DDD. Daily DDD would be 20/15 per exposed
day. An absent route match or dimension-incompatible reference produces
missing DDD, not zero or a guessed reference.

## Count treatments over a window

Half the people also receive medicine B, ingredient **984002**, on
January 20–21.

``` r
polypharmacy <- ds.omop.polypharmacy(start_date = "2020-01-01", end_date = "2020-01-31",
  grouping = "ingredient", newobj = "D_polypharmacy", datasources = conns)
dsBaseClient::ds.table("D_polypharmacy$n_treatments",
  datasources = conns)$output.list$TABLES.COMBINED_all.sources_counts
```

    #> D_polypharmacy$n_treatments
    #>  1  2 NA
    #> 24 24  0

Twenty-four people have one distinct ingredient and twenty-four have
two. Repeated prescriptions do not increase that number. This is **any
use during the window**, not maximum concurrent treatment. Combination
products contribute all mapped ingredients; unmapped drugs are excluded.
People without mapped exposure receive zero. The assigned categories are
`0-4`, `5-9` and `10+`.

`grouping = "atc"` and `atc_level = 4L` count distinct mapped ATC
ancestors instead. Vocabulary coverage therefore matters to the
interpretation of zero.

## Read treatment pathways as protected aggregates

``` r
paths <- ds.omop.treatment_pathways(start_date = "2020-01-01", end_date = "2020-01-31",
  gap_days = 0L, datasources = conns)
paths
```

    #> <dsomop_result>
    #> Servers: site
    #> Type: both (per-server and pooled results)
    #>
    #> $site
    #>                 pathway person_count
    #> 1                984001           20
    #> 2 984001 > gap > 984002           20
    #>
    #> $pooled: the same as $site (one server)
    #>
    #> Protection:
    #>   all servers: standard DataSHIELD controls
    #>   Standard DataSHIELD disclosure controls: small cells are removed, counts are banded and statistics need enough persons.

The pathway labels use treatment IDs. One group has ingredient 984001
alone; the other has `984001 > gap > 984002`. Both groups contain 24
people, so their five-person count bands begin at 20. Unlike dose and
polypharmacy, this API returns only pathway counts; it has no
individual-path assignment route.

Aggregate pathway windows must span at least 30 days. Start and end
dates are expanded to calendar-month boundaries, and the gap uses the
public day grid. A cohort scope must meet the minimum person count
before analysis. An empty protected result is valid and does not
distinguish zero contributors from a group below the release threshold.

Same-treatment intervals can merge across at most `gap_days` uncovered
days. Overlapping treatments form sorted combinations; internal
uncovered intervals are `gap`, and adjacent identical states collapse.
People without mapped exposure contribute no pathway. Rare complete
pathways are grouped into `other`, which must itself meet the support
threshold. An omitted path is not a known zero. This implements the
stated era/gap/combination rules, not every option of an external
treatment-patterns workflow.

## Infer pregnancy episodes, then choose the index

The resource has 30-week evidence at day 210 and a live-birth outcome at
day 280 for each of its 20 recorded female participants. The HIP route
infers episodes from coded outcome and gestation evidence across
condition, procedure, observation and measurement tables.

``` r
episodes <- ds.omop.pregnancy_episodes(start_date = "2020-01-01", end_date = "2020-12-31",
  outcome = "LB", newobj = "D_pregnancy", datasources = conns)
dsBaseClient::ds.dim("D_pregnancy", datasources = conns)
```

    #> $`dimensions of D_pregnancy in site`
    #> [1] 20  2
    #>
    #> $`dimensions of D_pregnancy in combined studies`
    #> [1] 20  2

The private table has 20 episodes. Default eligibility uses recorded
female sex and ages 15–55. The evidence window is applied **before
inference**, so an inferred start may precede its lower bound. The
public route is outcome-anchored; gestation-only episodes are excluded.
Outcome selection occurs after inference. An inferred episode is an
algorithmic construct, not an observed conception date.

For an indexed recipe, retain the private inferred start and end
directly:

``` r
pregnancies <- omop_recipe(
  populations = omop_population("pregnancies", index = omop_index(
    omop_pregnancy_source(start_date = "2020-01-01", end_date = "2020-12-31",
      outcome = "LB"), select = "all", end = omop_end("interval_end"))),
  variables = list(duration = omop_time_between("index", "index_end")),
  outputs = omop_output("pregnancies", rows = "pregnancies"))
recipe_execute(pregnancies, out = c(pregnancies = "D_pregnancy_duration"), datasources = conns)
dsBaseClient::ds.mean("D_pregnancy_duration$duration", type = "combine",
  datasources = conns)$Global.Mean
```

|                 | EstimatedMean | Nmissing | Nvalid | Ntotal |
| :-------------- | ------------: | -------: | -----: | -----: |
| studiesCombined |           280 |        0 |     20 |     20 |

The mean inferred duration is 280 elapsed days. No individual dates
return. For membership scoping rather than episode indexing,
`ds.omop.pregnancy_episodes(as_cohort = TRUE, ...)` returns a reusable
temporary cohort handle. The assigned covariate table uses the ordinary
date policy; changing its date presentation does not change the private
index computation.

## Count people through eligibility steps

Attrition counts people, even when a population has multiple episodes
per person. Build the criteria in the intended order.

``` r
eligible <- omop_recipe(
  populations = omop_population("eligible", filters = list(
    omop_has(omop_event("observation", 900001L)),
    omop_filter_sex("female"),
    omop_person(omop_where(year_of_birth == 1980L)))),
  variables = list(age = omop_age()),
  outputs = omop_output("people", rows = "eligible", grain = "person"))
recipe_attrition(eligible, population = "eligible", datasources = conns)
```

    #> <dsomop_result>
    #> Servers: site
    #> Type: both (per-server and pooled results)
    #>
    #> $site
    #>   step   inclusion person_count   status
    #> 1    0     initial           45 released
    #> 2    1 inclusion_1           20 released
    #> 3    2 inclusion_2           10 released
    #> 4    3 inclusion_3            0 released
    #>
    #> $pooled: the same as $site (one server)
    #>
    #> Protection:
    #>   all servers: standard DataSHIELD controls
    #>   Standard DataSHIELD disclosure controls: small cells are removed, counts are banded and statistics need enough persons.

The initial row starts before these eligibility criteria, while
retaining any index, parent and coverage rules. The education criterion
retains 24 people; recorded female sex retains ten; the final public
teaching group contains four. This resource’s tabulation threshold is
three, so four passes and is released as the **0–4 band**, displayed as
`0` with status `released`. That zero does not mean an empty group. A
step below the threshold instead retains its public label with a missing
count and `suppressed` status. Do not subtract neighboring bands to
reconstruct withheld counts or exact losses.

Recipe attrition uses the selected population’s top-level AND children
as steps; an OR or NOT tree is one step. For a cohort specification, the
parallel API is `ds.omop.cohort.attrition(spec, datasources = conns)`,
using its ordered `inclusion_criteria`. Intermediate populations stay
private. A pooled step is missing if any contributing site’s required
count is unavailable.

## Exercise: shorten the dose window

Predict the dose per exposed day for January 6–10, then run it.

Solution

``` r
overlap <- ds.omop.dose(start_date = "2020-01-06", end_date = "2020-01-10",
  newobj = "D_overlap_dose", datasources = conns)
dsBaseClient::ds.mean("D_overlap_dose$average_daily_dose", type = "combine",
  datasources = conns)$Global.Mean
```

|                 | EstimatedMean | Nmissing | Nvalid | Ntotal |
| :-------------- | ------------: | -------: | -----: | -----: |
| studiesCombined |          1500 |        0 |     48 |     48 |

Half of each ten-day prescription contributes: 5,000 + 2,500 mg over
five days, giving 1,500 mg/day. The larger daily amount follows the
declared overlap and proration model; it does not demonstrate actual
ingestion.

**Next:** [30. A complete study
record](https://isglobal-brge.github.io/dsOMOPClient/articles/book-30-study.md).
