<div id="main" class="col-md-9" role="main">

# 2. Resources, connections and symbols

<div class="learn-box">

**What you will learn**

Distinguish a connection, a resource and a symbol, and change databases
deliberately.

</div>

**You need:** the client packages and the Opal login from [Getting
started](https://isglobal-brge.github.io/dsOMOPClient/articles/book-00-start.md).
This chapter uses `omop.gibleed` and `omop.synthea`.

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

## Three names with different jobs

A **connection** is a logged-in DataSHIELD session. A **resource**
describes how the server opens a database. A **symbol** is an object
name in that session. Here `site` names the connection, `omop.gibleed`
selects the resource and `omop` names the attached database handle.

<div id="cb2" class="sourceCode">

``` r
DSI::datashield.symbols(conns)
```

</div>

Under `site`, `omop` is the private handle that `ds.omop.login()`
created. Later, `D_people` will name a table created by a recipe, rather
than a database handle.

</div>

<div class="section level2">

## Use a handle explicitly

<div id="cb3" class="sourceCode">

``` r
ds.omop.table.stats("person", symbol = "omop", datasources = conns)
```

</div>

The request goes to GiBleed through `omop`: its person count is 2,694.
Most dsOMOP calls default to `symbol = "omop"`, so you can omit it when
you have just one attached database. `ds.omop.server.version()` reports
the server’s installed and available methods, independently of any
database handle.

</div>

<div class="section level2">

## Switch resources

Release the attached resource, then attach another one through the same
login:

<div id="cb4" class="sourceCode">

``` r
ds.omop.disconnect(datasources = conns)
ds.omop.connect(resource = "omop.synthea", datasources = conns)
ds.omop.table.stats("person", datasources = conns)
```

</div>

The person count is now 28. The handle is still called `omop` even
though its database changed. Switching does not combine the two
populations.

<div id="cb5" class="sourceCode">

``` r
ds.omop.disconnect(datasources = conns)
ds.omop.connect(resource = "omop.gibleed", datasources = conns)
ds.omop.table.stats("person", datasources = conns)
```

</div>

The count of 2,694 confirms that GiBleed is attached again. Choosing the
resource explicitly prevents running a lab analysis against its empty
numeric fields.

</div>

<div class="section level2">

## Exercise 1: keep two handles in one session

Attach `omop.synthea` as `labs`, keeping `omop` attached to GiBleed.
List the names and count people through each. Does attaching `labs`
combine them?

Solution

<div id="cb6" class="sourceCode">

``` r
ds.omop.connect(resource = "omop.synthea", symbol = "labs", datasources = conns)
DSI::datashield.symbols(conns)
```

</div>

`labs` and `omop` are two distinct handles in the same session.

<div id="cb7" class="sourceCode">

``` r
ds.omop.table.stats("person", stats = "persons", symbol = "omop", datasources = conns)
ds.omop.table.stats("person", stats = "persons", symbol = "labs", datasources = conns)
ds.omop.disconnect(symbol = "labs", datasources = conns)
```

</div>

`omop` gives 2,694 and `labs` gives 28. Each is a separate released
count; the populations were not combined. Disconnecting `labs` leaves
`omop` available.

</div>

<div class="section level2">

## Exercise 2: diagnose a wrong name

Ask for a person count through `missing_handle`. What needs fixing: the
table name or the handle name?

Solution

<div id="cb8" class="sourceCode">

``` r
ds.omop.table.stats("person", symbol = "missing_handle", datasources = conns)
```

</div>

The message identifies a missing session handle. It says nothing about
whether the database has a person table. Use `omop`, or attach a
resource under the name you intend to query.

</div>

<div class="section level2">

## End the session

<div id="cb9" class="sourceCode">

``` r
ds.omop.disconnect(datasources = conns)
DSI::datashield.logout(conns)
```

</div>

Disconnect releases the database handle; logout ends the DataSHIELD
session. The next chapter logs in again.

</div>

<div class="section level2">

## Recap

A resource selects a database, a connection carries requests, and a
symbol names a private server object. Check the selected resource before
analysing it.

**Next:** [3. Exploring the
CDM](https://isglobal-brge.github.io/dsOMOPClient/articles/book-03-explore.md).

</div>

</div>
