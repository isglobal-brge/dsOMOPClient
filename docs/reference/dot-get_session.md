<div id="main" class="col-md-9" role="main">

# Retrieve a stored OMOP session

<div class="ref-description section level2">

Looks up a previously created `omop_session` object by its symbol name
in the internal client environment. Stops with an informative error if
no session with that symbol exists.

</div>

<div class="section level2">

## Usage

<div class="sourceCode">

``` r
.get_session(symbol = "omop")
```

</div>

</div>

<div class="section level2">

## Arguments

-   symbol:

    Character; the session symbol to look up.

</div>

<div class="section level2">

## Value

The `omop_session` object.

</div>

</div>
