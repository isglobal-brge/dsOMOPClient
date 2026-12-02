# Choose an analysis route

Start with `ds.omop.routes()` or select a question family. The returned
table names the API, the protection route, its condition and its reason.
Printing the table with `detail = "full"` expands the short guide.

## Details

Counts, distributions and crosstabs use their registered aggregate
readers; ordinary readers apply support checks, suppression and count
banding. Bounded statistics also have a dedicated protected route.
Models, longitudinal panels, survival rows and derived variables start
with private server tables and a final distinct-person release gate. The
downstream modelling package applies its own disclosure rules.

For a catalogue or OHDSI analysis, pass its id in `analysis`. Each
server's current declaration determines the guide. `scoped = TRUE`
describes a proposed cohort/table scope without sending any cohort data.
Fixed-synopsis DP and heuristic realised-sticky noise are separate
routes; DP-only mode refuses requests requiring the latter or standard
statistics. Unsupported metadata is reported as unavailable guidance.
The actual release's protection label and execution checks always take
precedence.

## See also

`ds.omop.routes`, `ds.omop.analysis.list`, `recipe_explain`,
`omop_privacy`
