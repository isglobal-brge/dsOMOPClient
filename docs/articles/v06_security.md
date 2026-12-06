<div id="main" class="col-md-9" role="main">

# Security and Disclosure Controls

<div class="section level2">

## Release 2.10.5 behavior

Private numeric expressions, formulas and recorded-day reduction remain
subject to the final publication gate. Checked arithmetic refuses
inexact signed64 to binary64 conversion, including unnamed
intermediates. Category presentation and source absence retain their
typed missingness/provenance contracts.

All OHDSI summaries use the server nfilter controls: distinct-person
support, whole-table small-cell suppression and dsBase distribution
controls. See [OHDSI
summaries](https://isglobal-brge.github.io/dsOMOPClient/articles/v08_ohdsi_summaries.md)
and the disclosure contract.

</div>

<div class="section level2">

## Overview

dsOMOP applies endpoint-specific disclosure controls to its assignment
and aggregate methods. It reads standard DataSHIELD thresholds plus
`dsomop.*` server options configured by the administrator; the client
cannot change these options through the dsOMOP API.

These controls are one layer of a DataSHIELD deployment, not a complete
security boundary by themselves. The administrator must also review the
complete method allowlist: the `omop.table` class and `dsomop_protected`
attributes are enforced by dsOMOP methods, but do not constrain
arbitrary methods exported by another server package.

`ds.omop.connect()` enforces one non-negotiable allowlist preflight:
every connected node must return a complete AggregateMethods inventory,
and the connection is rejected if a method is named `c`/`list` or
aliases an unqualified or qualified `c`/`list` target (`c`, `list`,
`base::c` or `base::list`). Those generic containers can otherwise wrap
and return a protected object without passing through a reviewed
disclosure endpoint. This check applies even with `strict = FALSE`;
administrators must remove such methods from all server profiles before
dsOMOPClient will assign the resource. It is defence in depth rather
than a server sandbox: a caller using DSI directly does not pass through
this client preflight.

</div>

<div class="section level2">

## The per-person gate

The principal assignment control counts distinct genuine persons on each
final materialised patient component, validating direct or roster
lineage. A small or empty private intermediate is allowed; every
independently accessible patient component of a published family must
pass `nfilter.subset`. Person-bearing plan/recipe extractions, cohort
creation/combination/`from_table`, and dsOMOP’s data-manipulation verbs
flow through this gate. Duplicated longitudinal records cannot satisfy
it by themselves.

Aggregate endpoints implement their documented combination of person
support, whole-table suppression and dsBase distribution methods. New
endpoints must be reviewed explicitly; merely registering a method does
not make its result disclosure-safe.

All OHDSI summaries use the server nfilter controls: distinct-person
support, whole-table small-cell suppression and dsBase distribution
controls. See [OHDSI
summaries](https://isglobal-brge.github.io/dsOMOPClient/articles/v08_ohdsi_summaries.md)
and the disclosure contract.

</div>

<div class="section level2">

## The person token

Row-level person and subject keys in dsOMOP assignment outputs are
replaced by a pseudonymous person token:

-   It contains deterministic AES-256-CBC ciphertext under a
    per-resource secret and a keyed HMAC. The same id maps to the same
    token while the same persisted resource key is available.
-   Resource-separated keys produce different tokens, preventing direct
    token matching across independently configured resources. The
    optional global key is an exception and does not provide that
    separation.
-   Its form is `p2<ciphertext>.<HMAC>`. The `p` prefix makes numeric
    coercion fail, and the HMAC is verified before any server-side
    reversal.
-   Reversal is used only on the server for controlled operations such
    as `ds.omop.cohort.from_table()`; the key never goes to the client.

The token is tagged `dsomop_protected`, so dsOMOP’s factor/level and
manipulation methods refuse to expose, filter or group it. Other direct
identifier columns are removed from dsOMOP assignment outputs. It must
nevertheless be treated as a protected high-cardinality pseudonym: the
server method allowlist must prevent unrelated methods from exposing it,
and the resource key must remain a server secret.

</div>

<div class="section level2">

## Persistent pseudonym identity

`configure` may prepare the state directories, but it deliberately does
not create key material: installation may run as root or while building
an image. `.onLoad()` performs no key generation either. The first real
resource-handle creation validates an injected secret or atomically
creates a 32-byte node root in the automatically resolved state
directory (`$DSOMOP_STATE_DIR` can optionally override it);
installation/check/dev loads do not bootstrap it. No owner setting or
manual key provisioning is needed. The directory is shared by workers
representing the same logical node; the secret directory and file are
required to have modes `0700` and `0600` respectively.

An optional externally managed setting is `DSOMOP_PSEUDONYM_ROOT` (or
the server-only R option `dsomop.pseudonym_root`). It accepts exactly 64
hexadecimal characters or at least 32 bytes of non-hex text; text is
reduced to 32 bytes with SHA-256. dsOMOP derives a different key for
each stable resource identity with keyed HMAC. An injected root is
validated but **not** copied into the state directory, so the deployment
secret manager must inject the same value into every worker and after
every restart. Supplying it only to `R CMD INSTALL` or a package build
process is therefore insufficient; it belongs in the actual DataSHIELD
service-runtime environment.

For exceptional resource-specific key management,
`DSOMOP_PSEUDONYM_KEY_<resource-hash>` supplies the exact resource key.
`<resource-hash>` is the first 32 lowercase hexadecimal characters of
SHA-256 over the UTF-8 stable resource identity; the node-root setting
is simpler for ordinary deployments. The global-key option is
default-deny because using one key for several resources enables
cross-resource token matching. Prefer a node root or exact
resource-scoped key. See the server administrator reference for the
optional global-key controls. Rotating any effective key intentionally
invalidates existing tokens. Raw key bytes are re-resolved when needed
and are not cached in the serializable DataSHIELD workspace handle. No
secret supplied through an environment variable or R option is copied
into dsOMOP’s state files.

The derivation context is the stable resource identity (normally its
resource URL, then name/server fallback). Renaming or repointing a
resource can therefore change its tokens even when the node root is
unchanged. Treat such a change as a key rotation, or pin the exact
per-resource key while saved objects are still in use.

</div>

<div class="section level2">

## Disclosure and federation

Analyst results use the dsBase disclosure contract: exact counts with
whole-table suppression for nonzero small cells, fixed quantiles, means
and standard deviations. Record cells also require distinct-person
support. Histograms use dsBase’s smallCellsRule, deterministic or
probabilistic method and standard options.

Every catalogue item has an immutable SAFE or DISCLOSIVE decision.
Closed items cannot be enabled by resource settings, options or an
administrator profile. Private extraction and pseudonymisation remain
server-side.

Client pooling operates only on the values each centre released. Missing
or suppressed contributions make the combined statistic unavailable, or
are listed explicitly as partial with contributing centres. Quantiles
use the ds.quantileMean weighted approximation. The DQD network view
lists pass, fail, suppressed and not-served centres separately and
labels a partial violation share.

The custodian can set `dsomop.dqd = FALSE` to withhold DQD as an
institutional choice. Check definitions and plausibility bounds are
pinned. The default is TRUE.

The server is pure R and needs no package configure or native build
step. Its pseudonymisation key is retained during upgrade. A
removal-only migration deletes the obsolete secret file on load; it
creates no replacement.

See [OHDSI
summaries](https://isglobal-brge.github.io/dsOMOPClient/articles/v08_ohdsi_summaries.md)
and the server’s `DISCLOSURE_CONTROL.md` for the item inventory and
release rules.

</div>

</div>
