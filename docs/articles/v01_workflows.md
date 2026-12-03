<div id="main" class="col-md-9" role="main">

# Workflow contracts and result views

This guide explains publication, federated results and interoperability
limits. Start with the [tutorial
book](https://isglobal-brge.github.io/dsOMOPClient/articles/book-00-start.md)
for a first session; use
[NEWS](https://isglobal-brge.github.io/dsOMOPClient/news/index.html) for
release-specific migration notes.

<div class="section level2">

## Plans, recipes and publication

Use `omop_study()` for a study with explicit baseline and follow-up
inputs, or compose `omop_event()`, `omop_population()`, `omop_reduce()`
and `omop_output()` for the advanced layer. Both produce the same typed
recipe language; `print()` shows defaults and `recipe_to_code()` prints
the advanced expansion. See [populations and
studies](https://isglobal-brge.github.io/dsOMOPClient/articles/v03_cohorts.html)
and [events and
outputs](https://isglobal-brge.github.io/dsOMOPClient/articles/v04_extraction.html),
including coded education level and cause of death. The examples require
authenticated connections and a study-specific CDM. Advertised
capabilities determine what an installed server runs.

Small private inputs are allowed. Each independently accessible final
patient component needs `nfilter.subset` distinct persons. Strict
servers refuse the whole plan on a small root; non-strict servers with
`on_small_site = "error"` return passing families and warn with
`partial` status. With `"skip"`, either server mode commits nothing at a
small site and returns NULL for it; passing sites remain. Only support
failure is skippable. Technical failures roll back the federation. Keep
the returned dynamic inventory rather than guessing names.

</div>

<div class="section level2">

## Federated result views

Aggregate APIs use the same result vocabulary as dsBaseClient:

<div id="cb1" class="sourceCode">

``` r
# conns holds the connections of an attached OMOP session.
per_site <- ds.omop.table.stats("person", type = "split", datasources = conns)
pooled   <- ds.omop.table.stats("person", type = "combine", datasources = conns)
both     <- ds.omop.table.stats("person", type = "both", datasources = conns)
```

</div>

The unified catalog covers QueryLibrary redesigns, Achilles,
CohortDiagnostics, CohortIncidence, Characterization, CohortMethod,
SCCS, PLP, EvidenceSynthesis, TreatmentPatterns and
FeatureExtraction-style local ports. Every aggregate catalog entry
publishes a server-owned pooling strategy: additive sufficient
statistics, reconstructed ratios, weighted moments and pooled variance,
inverse-variance effects, Kaplan-Meier risk sets, or an explicit
`not_poolable` reason. The client never guesses the algebra from a
column name. `ds.omop.ohdsi.results()` applies the same rule to reviewed
physical OHDSI result tables and never substitutes a same-named live
analysis.

Pooled counts are sums of site contributions. Without privacy-preserving
record linkage, a person represented in two databases contributes once
in each; local distinct-person counts likewise cannot be turned into a
global set union. Study/cohort identifiers and public bin definitions
must describe the same estimand on every participating node.

</div>

<div class="section level2">

## Current boundaries

Plans and recipes cover common epidemiological extraction shapes, but
not every possible relational or longitudinal estimand. In particular:

-   multi-table `long` recipes split into one output per source table;
    there is no arbitrary cross-table joined-long output;
-   federated `wide` output requires a closed integer `concept_set` and
    `translate_concepts = FALSE`; every declared concept has the same
    concept-ID-derived column on every node (filled with `NA` when
    locally absent), and no undeclared concept can enter the output.
    Wide output also requires at most one event per declared grain and
    concept, so the request must use deterministic event selection or an
    explicit reduction;
-   `event_select` defaults to global selection within a person/episode
    and can use `by = "concept"` for independent first/last-N selection
    per concept;
-   recurrent cohort episodes, regular episode-by-period panels, and
    named competing-risk, recurrent-event, counting-process and
    graph-declared multi-state outputs are first-class contracts.
    Multi-state plans accept an `mstate` transition matrix or an
    equivalent public adjacency graph, including cycles and repeated
    visits to a state; the graph cannot be inferred privately from site
    data and arbitrary SQL remains outside the contract;
-   sparse output supports person or indexed episode grain and includes
    a complete `personRef`; absent covariate rows represent zero for
    roster members with no qualifying event;
-   the local Query Library is curated and incomplete. The dedicated
    privacy path supports seven person-bounded sticky-noise primitives
    under the current `protected_release_fixed_basis_or_realised_v1`
    contract. Guarantees are route-qualified: a calibrated fixed vector
    on unchanged source data before exact-support admission, or
    realised-sticky protection without a finite joint epsilon claim.
    Eligible inputs carry authenticated semantic lineage and
    deterministic person-level contribution bounds. The pinned upstream
    snapshot is exhaustively classified as 129 executable bounded
    redesigns, 54 vocabulary/reference metadata questions and 18 blocked
    shapes; none authorizes literal upstream SQL.

Servers also impose configurable operational shape caps (by default
1,000 feature specifications, 1,000 pivoted concepts, 5,000 output
columns and 10,000 temporal bins, 100 selected events per episode/source
group, plus filter trees of depth 32, 1,024 nodes and 10,000 values, and
100 outputs per plan). Federated planning must respect the minimum
compatible value across participating servers. These bounds limit
memory/CPU amplification; they are separate from disclosure thresholds.

Staged descriptors point to private server-local files. Successful local
staging writes a version-2 manifest only after every file and descriptor
is complete. Each component carries an exact semantic contract, while
components of one composite output share a bundle contract and
pseudonym-key identity. Consumers must use the server-side resolver to
validate those contracts and the path rather than opening an embedded
filename directly. Descriptors are not downloads and do not grant access
to another service identity; cross-service consumption requires a
separately reviewed broker. SQL-backed long-event, intervals, survival,
temporal-covariate and person-period components stream without
materialising the complete result in R; wide/features, baseline and
person-level outputs still materialise before staging. Execution is
all-or-none for DataSHIELD-visible symbols, not a distributed filesystem
transaction: after a cross-node failure, already committed private files
may remain until handle cleanup, disconnect or TTL cleanup. See [Data
Extraction](https://isglobal-brge.github.io/dsOMOPClient/articles/v04_extraction.md)
and
[Security](https://isglobal-brge.github.io/dsOMOPClient/articles/v06_security.md)
for the precise contracts and limits.

</div>

<div class="section level2">

## Community development and extensions

Extensions that consume `omop.table` objects or staged descriptors
become part of the disclosure boundary. They should be separately
reviewed and allowlisted; the class name alone does not make a
downstream method safe.

</div>

<div class="section level2">

## Connection preflight and database support

`ds.omop.connect()` fails closed unless every server returns a complete
AggregateMethods inventory, and rejects methods named `c`/`list` or
aliases whose target is `c`, `list`, `base::c` or `base::list`. Those
generic constructors can otherwise wrap and return a protected server
object without a reviewed disclosure gate. This preflight is defence in
depth: these aliases are unsafe in the complete global DataSHIELD
profile, and a caller using DSI directly can bypass the client package.
dsOMOP does not publish them.

The server [administration
guide](https://github.com/isglobal-brge/dsOMOP/blob/main/inst/doc/administration.md)
contains the database capability matrix, resource parameters and OHDSI
alignment notes. Backend support is checked per construct; unsupported
constructs refuse at preflight with `dialect_unsupported`.

</div>

</div>
