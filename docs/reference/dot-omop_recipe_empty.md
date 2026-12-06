<div id="main" class="col-md-9" role="main">

# Build the empty recipe skeleton

<div class="ref-description section level2">

Internal base used by `omop_recipe`: a fresh recipe with the implicit
`"base"` population, empty slots, and the default plan options. The
declarative `omop_recipe(...)` starts from this skeleton and delegates
each supplied argument to the internal slot-filling setters, so the
declarative form is identical by construction to incremental building.

</div>

<div class="section level2">

## Usage

<div class="sourceCode">

``` r
.omop_recipe_empty()
```

</div>

</div>

<div class="section level2">

## Value

An empty `omop_recipe` object.

</div>

</div>
