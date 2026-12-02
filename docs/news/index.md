# Changelog

## dsOMOPClient 2.10.11

Use matching dsOMOP and dsOMOPClient 2.10.11 packages. No new server
methods need publishing.

OMOP Studio is back as an optional point-and-click interface
(`ds.omop.studio()`), and the book has new chapters for everything added
in this release: a library of 24 ready-made study templates; complete
OHDSI analysis catalogues (QueryLibrary, Achilles, HADES,
FeatureExtraction) with the protection each answer carries; data-quality
checks; derived clinical variables (scores, clinical formulas, kidney
injury stages, growth z-scores, doses, polypharmacy, treatment pathways,
pregnancy episodes, attrition tables); study bundles and
`ds.omop.routes()`; and OHDSI interoperability (covariate settings,
time-at-risk conventions, negative controls, ATLAS definitions,
PhenotypeLibrary and Strategus specifications). `recipe_explain()` now
opens with a short overview.

  - Aggregate attrition snaps nested numeric and date boundaries to
    public grids regardless of recipe names, while preserving concept
    IDs and valid date inputs. Fixed-date window anchors and offsets are
    added before snapping the effective lower/upper date to the
    first/last day of its month; relative recipe windows use the nearest
    signed day-grid point. Requested and effective parameters show any
    changes.
  - Aggregate recipe attrition now refuses nonzero `index.offset`,
    shifted Circe event dates or index ends, Circe collapse padding or
    `censor_start`, interval persistence, and nonzero offsets from
    computed `index_end` anchors. These compositions can change
    coverage, selection, grouping or clipped ends and cannot be
    faithfully flattened to one public bound. Use unshifted sources and
    express the complete boundary in one window, or use fixed-date
    bounds. Private recipe execution keeps its exact inputs.
  - Outcome/exposure concept IDs absent from the site’s `concept` table
    now match no events instead of falling back to raw IDs, including in
    incidence, interaction, SCCS, time-to-event, characterization, PLP
    and CohortMethod. Sites using local concepts must include them in
    their vocabulary. An explicit treatment-pattern filter that resolves
    to an empty set now matches nothing instead of the whole domain;
    omitting the filter still selects all.
  - CohortMethod and negative-control estimates reuse noise for
    definitions equivalent after vocabulary resolution; absent concept
    IDs and exclusions that remove nothing cannot create fresh draws.
    Different resolved definitions receive separate draws even when
    their realised outcomes are identical. Under unlimited queries those
    draws can be averaged; multi-concept definitions broaden this
    residual risk beyond 2.10.10. See the server’s
    DISCLOSURE\_CONTROL.md. Outcome definitions accept at most 10,000
    supplied concept and exclusion IDs and at most 10,000 expanded IDs
    per set.

## dsOMOPClient 2.10.10

Pooled summaries keep a stable shape across sites: non-numeric column
statistics report distinct-count bounds instead of a missing mean, and
value counts keep their person counts.

## dsOMOPClient 2.10.9

Use matching dsOMOP and dsOMOPClient packages for the study examples in
this book. Publish the installed server methods and options in the
selected Opal profile, then check its published and running versions
from the client.

Concept IDs are categories everywhere, with the same levels at every
site. Observed categories follow DataSHIELD’s factor-level rule (a
person’s repeated value counts once); declared lists
(`omop_concept_levels()`, recodes, label maps, concept sets) need no
discovery. When a site observes more categories than the rule admits,
the servers declare a public list that holds them, climbing the
vocabulary’s hierarchy only as far as needed; dates by month or week
declare every period of their observed years. Before a pooled model,
`ds.omop.drop_empty_levels()` drops levels that no site uses.

Tables work as in dsBase: `ds.omop.table()` returns `ds.table()`’s
object, per site and combined, also for two-way tables (`by =`).
Published labels keep only letters, digits, `.`, `_`, `-` and `+`, so
that every dsBase function can carry them on Opal; the codebook keeps
the exact names. Categories held by fewer than `nfilter.tab` people at a
site can be made missing for descriptive tables
(`ds.omop.drop_small_categories()`, `recipe_execute(small_categories =
"missing")`, `ds.omop.table(small = "missing")`); see [What stays
private](https://isglobal-brge.github.io/dsOMOPClient/articles/book-12-privacy.html#tables-when-some-categories-have-very-few-people).
Calls follow dsBaseClient’s conventions: `datasources =` for the
connections, and `type = "split"`, `"combine"` or `"both"` for per-site
and pooled results.

The package also provides numeric units, rounding, bins, thresholds,
transformations, change over time and clinical formulas. Categories
support declared ordering, labels, hierarchy groups and missing-value
policies. Each output has a codebook that records its column types and
presentation rules.

Start with [Getting
started](https://isglobal-brge.github.io/dsOMOPClient/articles/book-00-start.md),
explore the [worked
examples](https://isglobal-brge.github.io/dsOMOPClient/articles/book-showcase.md),
or read the [complete package release
history](https://github.com/isglobal-brge/dsOMOPClient/blob/main/NEWS.md).
