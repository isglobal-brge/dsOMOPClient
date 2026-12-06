<div id="main" class="col-md-9" role="main">

# Constructs that make a recipe need a v2 plan

<div class="ref-description section level2">

Language-2 objects, and `parent_id` (whose v1 rendering silently ignored
inheritance, defect B-8). A recipe without them is v1-expressible: it
executes as its unchanged 2.10.1 plan (plan execution itself needs
dsOMOP 2.10.3 servers: the publication status methods).

</div>

<div class="section level2">

## Usage

<div class="sourceCode">

``` r
.recipe_needs_v2(recipe)
```

</div>

</div>

</div>
