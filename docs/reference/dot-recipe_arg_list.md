<div id="main" class="col-md-9" role="main">

# Normalize a declarative slot argument to a list of items

<div class="ref-description section level2">

Each `omop_recipe()` slot accepts a single building-block object (e.g.
one `omop_output`) or a list of them. This coerces both forms to a list
so the delegation loop can iterate uniformly. `NULL` and the leaf-object
classes are wrapped into a one-element list; an already-supplied list is
returned unchanged (preserving any element names, e.g. filter IDs).

</div>

<div class="section level2">

## Usage

<div class="sourceCode">

``` r
.recipe_arg_list(x)
```

</div>

</div>

<div class="section level2">

## Arguments

-   x:

    A single building-block object, a list of them, or `NULL`.

</div>

<div class="section level2">

## Value

A list (possibly empty).

</div>

</div>
