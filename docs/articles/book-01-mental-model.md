<div id="main" class="col-md-9" role="main">

# 1. What DataSHIELD and OMOP mean

<div class="learn-box">

**What you will learn**

Distinguish a database, a private server object and a released summary.

</div>

**You need:** the client packages and the Opal login from [Getting
started](https://isglobal-brge.github.io/dsOMOPClient/articles/book-00-start.md).
This chapter uses `omop.gibleed`.

<div class="section level2">

## Start this chapter

<div id="cb1" class="sourceCode">

``` r
library(dsOMOPClient)
conns <- ds.omop.login("https://localhost:8443", user = "administrator",
  password = "password", resource = "omop.gibleed", server = "site")$conns
```

</div>

</div>

<div class="section level2">

## A shared table structure

OMOP is a common data model (CDM): a shared set of tables and column
meanings. `person` describes people; `visit_occurrence` describes
visits; `observation` holds other observations, which can include
questionnaire answers. A *concept* is a coded meaning, such as a
diagnosis. Its vocabulary supplies a name.

<div id="cb2" class="sourceCode">

``` r
tables <- ds.omop.tables(datasources = conns)$site
tables[tables$table_name %in% c("person", "visit_occurrence",
  "condition_occurrence", "drug_exposure", "measurement", "observation", "death"),
  c("table_name", "has_person_id")]
```

</div>

These seven clinical tables have a person field that links records to
people. The table names describe structure; they do not show anyone’s
records or prove that a table contains data.

</div>

<div class="section level2">

## Private objects have names

DataSHIELD sends approved operations to the server. An *assignment*
creates a private object there; an *aggregate* returns a checked
summary. Connecting has already assigned the database handle under the
name `omop`:

<div id="cb3" class="sourceCode">

``` r
DSI::datashield.symbols(conns)
```

</div>

`omop` is a name in the server session. Seeing that name does not
download the object behind it. Later, a recipe will create a private
analysis table such as `D_people`, whose name can appear in this same
list.

</div>

<div class="section level2">

## Send a question to the data

<div id="cb4" class="sourceCode">

``` r
ds.omop.table.stats("person", datasources = conns)
```

</div>

The released count is 2,694. Counts are exact when all nonzero cells
satisfy `nfilter.tab`; a small cell withholds the whole table. For the
person table, each row is one person, so the record and person counts
agree.

<div class="book-flow" role="img"
aria-label="Requests go to the server; private rows stay there; checked summaries return.">

<div>

**You**Choose events, variables and outputs.

</div>

→

<div>

**Server**Compute with private records and check releases.

</div>

→

<div>

**You see**Names of private objects and checked summaries.

</div>

</div>

Person keys, dates and answers stay on the server. Replacing a person
identifier with a pseudonym does not make the rows available to
download. Your workflow is to define an analysis table there, then ask
for summaries of it.

</div>

<div class="section level2">

## Exercise 1: rows or people?

Request the visit count and the number of people with visits. Can one
person contribute more than one visit?

Solution

<div id="cb5" class="sourceCode">

``` r
ds.omop.table.stats("visit_occurrence", datasources = conns)
```

</div>

The released visit count exceeds the number of people with visits: some
people have repeated visits. These are summaries, not a list of who
attended.

</div>

<div class="section level2">

## Exercise 2: a refusal is not a zero

Ask for statistics of the death table. Does an unavailable result
establish that nobody died?

Solution

<div id="cb6" class="sourceCode">

``` r
ds.omop.table.stats("death", datasources = conns)
```

</div>

The empty response contains no released statistics: there are too few
supporting people. GiBleed’s public source has an empty death table, but
the analyst response alone cannot distinguish an empty table from a
small withheld count. Do not replace a refusal with zero.

</div>

<div class="section level2">

## Recap

OMOP supplies familiar table meanings. DataSHIELD keeps rows at the
server; you receive names, metadata and checked summaries.

**Next:** [2. Resources, connections and
symbols](https://isglobal-brge.github.io/dsOMOPClient/articles/book-02-connect.md).

</div>

</div>
