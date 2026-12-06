<div id="main" class="col-md-9" role="main">

# 0. Getting started

<div class="learn-box">

**What you will learn**

Use the client packages to connect to the Opal server and choose a
resource.

</div>

<div class="section level2">

## Before you start

The book uses an Opal server at `https://localhost:8443`. Its
administrator has already loaded the data as OMOP CDM resources and
installed dsOMOP and dsBase on its R server. You work only on the client
side: you send requests and receive aggregate results, never patient
rows. The data are synthetic, so the results teach methods; they are not
clinical findings.

The commands are shown for execution in your own DataSHIELD session.
Results depend on the attached resource and its disclosure settings.

The client packages are already available on your computer. The
remaining chapters assume this login has been completed and the named
resource is attached.

</div>

<div class="section level2">

## Connect to the Opal server

`ds.omop.login()` logs in to the server and attaches one OMOP CDM
resource:

<div id="cb1" class="sourceCode">

``` r
library(dsOMOPClient)
conns <- ds.omop.login("https://localhost:8443", user = "administrator",
  password = "password", resource = "omop.gibleed", server = "site")$conns
```

</div>

Use the user name and password your administrator gave you, and keep
them out of shared scripts; with a personal access token, pass
`token = "<token>"` instead. `omop.gibleed` is the resource: project
`omop`, resource `gibleed`. `site` is the name this book gives the
connection. `conns` holds the connection, not patient rows; every later
call sends its request through it.

</div>

<div class="section level2">

## Check the connection

<div id="cb2" class="sourceCode">

``` r
ds.omop.status(datasources = conns)$ping[[1]]$alive
```

</div>

`TRUE` confirms that the DataSHIELD server answers. The next table
request checks the attached resource.

</div>

<div class="section level2">

## The resources on the server

Each chapter names the resource it uses. All of them are in the project
`omop`:

| Resource                                   | Contents                                                                                     |
|:-------------------------------------------|:---------------------------------------------------------------------------------------------|
| `omop.gibleed`                             | GiBleed: 2,694 synthetic people with visits, conditions and medicines; no numeric lab values |
| `omop.synthea`                             | Synthea27Nj: 28 synthetic people with numeric lab values and units                           |
| `omop.questionnaire`                       | A synthetic questionnaire study of 48 people, described below                                |
| `omop.questionnaire_vocab`                 | The questionnaire with a richer teaching vocabulary: codes, synonyms and hierarchies         |
| `omop.questionnaire_drugs`                 | The questionnaire vocabulary plus medicine supply histories                                  |
| `omop.questionnaire_formulas`              | The questionnaire plus serum creatinine and repeated same-day weights                        |
| `omop.questionnaire_clinical`              | The questionnaire with lipid, creatinine and adjudicated score inputs                        |
| `omop.questionnaire_growth`                | A synthetic child assessment with recorded length and implausibility examples                |
| `omop.questionnaire_medicines`             | The questionnaire with strengths, quantities and pregnancy evidence                          |
| `omop.questionnaire_ohdsi`                 | The questionnaire with teaching OHDSI results and twelve missing recorded-sex values         |
| `omop.questionnaire_site2`                 | A second site’s questionnaire, with different answers and wording                            |
| `omop.synthea_north`, `omop.synthea_south` | Synthea27Nj split into two sites with different people                                       |
| `omop.gibleed_north`, `omop.gibleed_south` | GiBleed split into two sites with different people                                           |

GiBleed and Synthea27Nj are the public OHDSI Eunomia datasets. Analyst
results release exact counts after the whole table passes the small-cell
rule.

The questionnaire study has four groups of twelve people. Two groups
answer the education question twice, swapping Secondary and University
between their first and last answers; they also answer a yes/no fever
question. One group has only a birth year; one has neither visits nor a
death record. Knowing this design lets you predict the results of later
chapters:

| Item                        | Total | Female | Male |
|:----------------------------|------:|-------:|-----:|
| People                      |    48 |     20 |   28 |
| Education respondents       |    24 |     10 |   14 |
| Education answer rows       |    48 |     20 |   28 |
| Fever answer rows           |    24 |     10 |   14 |
| Inpatient visits            |    24 |     10 |   14 |
| Outpatient visits           |    36 |     14 |   22 |
| 2023: myocardial infarction |    12 |      4 |    8 |
| 2023: pneumonia             |     6 |      3 |    3 |
| 2024: myocardial infarction |    12 |      4 |    8 |
| 2024: pneumonia             |     6 |      3 |    3 |
| Survivors                   |    12 |      6 |    6 |

There are 24 education respondents but 48 education answer rows: an
answer row is not a person.

</div>

<div class="section level2">

## Exercise 1: choose the lab resource

Attach `omop.synthea` instead of GiBleed and request its person count.
How can you tell that you are no longer querying GiBleed?

Solution

<div id="cb3" class="sourceCode">

``` r
ds.omop.disconnect(datasources = conns)
ds.omop.connect(resource = "omop.synthea", datasources = conns)
ds.omop.table.stats("person", datasources = conns)
```

</div>

The person count is 28, the exact number of people in Synthea27Nj.
GiBleed has 2,694 people. Released counts are exact after the server’s
checks. `ds.omop.disconnect()` releases the attached resource; the login
stays open.

</div>

<div class="section level2">

## Exercise 2: log in again

End the session, then log in again with GiBleed. Confirm the database
with a person count, rather than checking only that a connection has a
name.

Solution

<div id="cb4" class="sourceCode">

``` r
ds.omop.disconnect(datasources = conns)
DSI::datashield.logout(conns)
conns <- ds.omop.login("https://localhost:8443", user = "administrator",
  password = "password", resource = "omop.gibleed", server = "site")$conns
```

</div>

<div id="cb5" class="sourceCode">

``` r
ds.omop.table.stats("person", datasources = conns)
```

</div>

The count is back to 2,694. Disconnect releases the resource; logout
closes the DataSHIELD session. A new login starts a new session.

</div>

<div class="section level2">

## Recap

`ds.omop.login()` opens a resource on the server, and `conns` carries
your requests.

**Next:** [1. What DataSHIELD and OMOP
mean](https://isglobal-brge.github.io/dsOMOPClient/articles/book-01-mental-model.md).

</div>

</div>
