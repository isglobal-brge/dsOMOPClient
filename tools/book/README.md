# Book build files

Readers of the tutorial book connect to an existing Opal server; they need none
of these files. The book's outputs are produced with a local DataSHIELD server
(DSLite) that holds the same resources as that Opal. Each chapter opens it in a
hidden setup chunk.

- `load-practice.R` loads the public synthetic GiBleed and Synthea27Nj datasets;
  it uses `load-numeric.R`.
- `connection.R` opens a resource on the local server with
  `book_connect("gibleed")`, `book_connect("numeric")` or
  `book_connect("questionnaire", ...)`; `book_switch()` and `book_disconnect()`
  close or replace it.
- `practice.R` supplies the local server for GiBleed and Synthea27Nj, with the
  Opal resource names `omop.gibleed` and `omop.synthea`, and their two-site splits.
- `fixture.R` supplies the synthetic questionnaire study: four groups of twelve
  people, education answers that change over time, visits, and deaths in 2023 and
  2024. `two_sites = TRUE` adds a second site with different answers and wording;
  `categories`, `drug_histories` and `formulas` add the teaching vocabulary,
  medicine supply histories, and serum creatinine with repeated same-day weights.
- `advanced-fixture.R` supplies independent `advanced = "clinical"`, `"growth"`,
  `"medicines"` and `"ohdsi"` questionnaire extensions. These correspond to the
  four named chapter resources. They contain only invented teaching records,
  including a deliberately incomplete lab input, an implausible length, an
  invented DDD example and protected aggregate result-table fixtures. Clinical
  components carry an explicit dimensionless unit. The pregnancy evidence uses
  public concept IDs from the installed HIP definition.
- `display.R` prints a data frame or matrix left at the end of a step as a table
  when the book is knitted. Its `book_*` display functions are no longer used by
  the chapters.
- `case-helpers.R` and `capstone.R` are kept for maintainer checks.
- `EunomiaDatasets-LICENSE.txt` is the licence for the public synthetic datasets.

The questionnaire medicine (950001) supports new-user and supply examples.
Questionnaire body weight (950002) and kilogram (9529) support numeric examples;
with the formula option, twelve people have two weights on the same day.
These local teaching concepts are separate from the public clinical datasets.

## Knit and inspect one chapter

Install the matching server and client in an isolated R library, with DSLite,
dsBase, dsBaseClient, knitr, rmarkdown, DBI, RSQLite and the package dependencies.
Pandoc is needed only for the HTML inspection. DuckDB is used by the public
practice-data loader. Shiny and bslib are needed for the Studio app-object step.
Use the real installed APIs; do not mock aggregate answers or weaken gates.

From the client package root:

```sh
Rscript tools/book/load-practice.R /path/to/practice-data
mkdir -p /path/to/render
BOOK_PRACTICE_DIR=/path/to/practice-data Rscript tools/book/build-chapter.R book-25-analyses /path/to/render
```

Set `R_LIBS_USER` for the isolated library and `RSTUDIO_PANDOC` if Pandoc is not
on PATH. `build-chapter.R` knits the `.Rmd.orig` to its checked-in `.Rmd` and
renders that article once to the chosen scratch directory. It reports
`KNIT_AND_RENDER_OK` only after both steps succeed. It creates temporary work
and synthetic-only state directories and uses the existing disclosure settings.
The Linux build server links the package's tools and vignette inputs into that
work directory; saved study files cannot leak between chapter builds. All named
local sessions and temporary work files are closed/removed on exit. Console
output keeps the book's `#>` prefix and generated trailing whitespace is removed.
No package code is patched and no pkgdown site build is invoked.

The chapter 26 input downloads live in `vignettes/book-files/`. The public
PhenotypeLibrary JSON is unchanged, with source/hash provenance and its Apache
licence beside it. The two other JSON documents are original teaching study
definitions. The render helper copies these assets alongside the inspection
HTML. Chapter 26 explicitly lists these files in its `resource_files` metadata
for the final pkgdown build, preserving `articles/book-files/` paths.
Hidden setup copies them to local filenames used by the analyst
calls; no setup/helper code appears in the knitted chapter.

Inspect executed outputs against the adjacent prose, including refused or
suppressed answers, not only the R process exit status. DSI readers can return
an error-bearing result object without throwing an R error. Intentional refusal
exercises explicitly use `error = TRUE`; all other chunks fail the build on an
R error. Generated local study files from interrupted builds can be removed
after inspecting the evidence. Keep only the source and knitted articles in git;
delete disposable datasets, downloaded build tools and scratch HTML at handoff.


To regenerate a guide containing runnable commands without captured output, use
`Rscript tools/book/build-chapter.R book-00-start /tmp commands-only`.
The maintained guides use this form; the public GiBleed and Synthea databases
are obtained separately. To execute the chapter against those fixtures and
capture current output, omit `commands-only`. Never reuse output captured under
a different package version. Build the website with `Rscript tools/build-site.R`.
