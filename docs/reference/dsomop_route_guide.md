<div id="main" class="col-md-9" role="main">

# Choose an analysis route

<div class="ref-description section level2">

Start with `ds.omop.routes()` or select a question family. The returned
table names the API, the disclosure controls, their condition and its
reason. Printing the table with `detail = "full"` expands the short
guide.

</div>

<div class="section level2">

## Details

Counts, distributions and crosstabs use their registered aggregate
readers; readers apply the dsBase support and small-cell rules. Typed
summaries expose the reviewed statistics of private tables. Models,
longitudinal panels, survival rows and derived variables start with
private server tables and a final distinct-person release gate. The
downstream modelling package applies its own disclosure rules.

For a catalogue or OHDSI analysis, pass its id in `analysis`. Each
server's current declaration determines the guide. `scoped = TRUE`
describes a proposed cohort/table scope without sending any cohort data.
Unsupported metadata is reported as unavailable guidance. The actual
release's disclosure rule and execution checks always take precedence.

</div>

<div class="section level2">

## See also

<div class="dont-index">

`ds.omop.routes`, `ds.omop.analysis.list`, `recipe_explain`,
`omop_summary`

</div>

</div>

</div>
