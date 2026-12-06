<div id="main" class="col-md-9" role="main">

# Event category projections and identity indicators

<div class="ref-description section level2">

Event category projections and identity indicators

</div>

<div class="section level2">

## Usage

<div class="sourceCode">

``` r
omop_category_rows(event, value = NULL, category_spec = NULL)

omop_category_indicators(variable, keys, missing = "propagate")
```

</div>

</div>

<div class="section level2">

## Arguments

-   event:

    Typed event or registered event name.

-   value:

    Registered concept-valued role; NULL selects the primary concept.

-   category_spec:

    Explicit category presentation.

-   variable:

    A category variable declaration.

-   keys:

    Named stable category keys; names are suffixes.

-   missing:

    propagate or zero for ordinary available NA.

</div>

<div class="section level2">

## Value

A variable declaration or named immutable bundle of declarations.

</div>

</div>
