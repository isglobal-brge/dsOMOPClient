<div id="main" class="col-md-9" role="main">

# dsOMOPClient

<div class="section level1">

`dsOMOPClient` is the analyst interface to [OMOP Common Data
Model](https://www.ohdsi.org/data-standardization/) databases in
[DataSHIELD](https://www.datashield.org/). It builds typed plans and
recipes for exploration, cohorts, study tables and reviewed analyses,
and sends them to [dsOMOP](https://github.com/isglobal-brge/dsOMOP) on
each server. Individual records stay on the servers; the client receives
protected summaries and metadata about assigned objects.

<div class="section level2">

## Installation and matching versions

| Role                     | Install                              | Release pair             |
|--------------------------|--------------------------------------|--------------------------|
| Analyst                  | dsOMOPClient on your computer        | dsOMOPClient **2.10.14** |
| DataSHIELD administrator | dsOMOP in the server’s R environment | dsOMOP **2.10.14**       |

Use R 4.3 or later (the current DSI and DSOpal require it) and matching client/server versions at every site.
Install the released client by tag; DSOpal supplies the driver for the
Opal quick start.

<div id="cb1" class="sourceCode">

``` r
install.packages(c("remotes", "DSOpal"))
remotes::install_github("isglobal-brge/dsOMOPClient", ref = "2.10.14")
```

</div>

Administrators install the **server** package from tag `2.10.14` through
Opal’s DataSHIELD package UI or
`opalr::dsadmin.install_github_package()`, then publish its methods and
options into the selected profile after installation or upgrade. See the
[server installation
instructions](https://github.com/isglobal-brge/dsOMOP#datashield-administrators)
for Opal/Rock clusters, Armadillo profiles, database drivers and
resource setup. The client does not install or configure the server.

</div>

<div class="section level2">

## Analyst quick start

An administrator must supply an account and an accessible OMOP resource.
Set `OPAL_URL` and `OPAL_TOKEN` locally, then replace `project.omop`
with the project-qualified resource name. These are DataSHIELD
credentials; database credentials stay on the server.

<div id="cb2" class="sourceCode">

``` r
library(DSOpal)
library(dsOMOPClient)
conns <- ds.omop.login(
  url = Sys.getenv("OPAL_URL"), token = Sys.getenv("OPAL_TOKEN"),
  resource = "project.omop", server = "site1"
)$conns

ds.omop.client.version()
ds.omop.server.version(datasources = conns)
ds.omop.tables(datasources = conns)
ds.omop.columns(table = "person", datasources = conns)

ds.omop.disconnect(datasources = conns)
DSI::datashield.logout(conns)
```

</div>

For existing DSI connections, attach the resource with
`ds.omop.connect(resource = "project.omop", datasources = conns)`. The
version check reports installed and published server versions and
missing methods. Continue with the [tutorial
book](https://isglobal-brge.github.io/dsOMOPClient/articles/book-00-start.html)
for recipes, study outputs and analyses.

</div>

<div class="section level2">

## Optional OMOP Studio

[OMOP
Studio](https://isglobal-brge.github.io/dsOMOPClient/articles/book-32-studio.html)
is a Shiny interface to the same public functions. With an attached OMOP
session and its connections in `conns`, run this before disconnecting:

<div id="cb3" class="sourceCode">

``` r
install.packages(c("shiny", "bslib", "dsBaseClient"))
ds.omop.studio(conns = conns)
```

</div>

Studio needs shiny \>= 1.8.0, bslib \>= 0.7.0 and dsBaseClient \>=
6.3.0. Published factor tables also need dsBase methods on the selected
servers. Closing Studio leaves the DataSHIELD connections open.

</div>

<div class="section level2">

## Documentation and privacy

-   [Tutorials and package
    site](https://isglobal-brge.github.io/dsOMOPClient/), [worked
    examples](https://isglobal-brge.github.io/dsOMOPClient/articles/book-showcase.html)
    and [function
    reference](https://isglobal-brge.github.io/dsOMOPClient/reference/index.html)
-   [Workflow contracts and result
    views](https://isglobal-brge.github.io/dsOMOPClient/articles/v01_workflows.html),
    [extraction](https://isglobal-brge.github.io/dsOMOPClient/articles/v04_extraction.html)
    and
    [security](https://isglobal-brge.github.io/dsOMOPClient/articles/v06_security.html)
-   [Protected releases and
    pooling](https://isglobal-brge.github.io/dsOMOPClient/articles/v08_protected_releases.html)
    and the server’s
    [DISCLOSURE_CONTROL](https://github.com/isglobal-brge/dsOMOP/blob/main/DISCLOSURE_CONTROL.md)
-   [NEWS](https://github.com/isglobal-brge/dsOMOPClient/blob/main/NEWS.md)
    and [GitHub
    releases](https://github.com/isglobal-brge/dsOMOPClient/releases)

The server’s method allowlist, options and database permissions
determine what can be released. Downstream analysis methods need their
own disclosure controls; protected-release guarantees apply to their
declared routes, not the whole history of analyses. Consult the privacy
guides when interpreting suppressed, per-site or pooled results.

</div>

<div class="section level2">

## Licence, citation and support

The package uses the [MIT
licence](https://github.com/isglobal-brge/dsOMOPClient/blob/main/LICENSE).
See the [reference-data
licences](https://github.com/isglobal-brge/dsOMOPClient/blob/main/inst/REFERENCE_DATA_LICENSES.md)
and [file
inventory](https://github.com/isglobal-brge/dsOMOPClient/blob/main/inst/REFERENCE_DATA_LICENSES.csv)
for bundled assets. Use `citation("dsOMOPClient")` for your installed
version and cite `dsOMOP` for the server package. Report problems or
feature requests in [GitHub
issues](https://github.com/isglobal-brge/dsOMOPClient/issues), with
package versions and a synthetic example without credentials or patient
records.

</div>

</div>

</div>
