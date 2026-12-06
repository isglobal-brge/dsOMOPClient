<div id="main" class="col-md-9" role="main">

# Describe output tables without querying patient data

<div class="ref-description section level2">

Describe output tables without querying patient data

</div>

<div class="section level2">

## Usage

<div class="sourceCode">

``` r
recipe_codebook(x, output = NULL, component = NULL)
```

</div>

</div>

<div class="section level2">

## Arguments

-   x:

    A bound recipe or execution result carrying release metadata.

-   output:

    Optional exact output name.

-   component:

    Optional exact component name.

</div>

<div class="section level2">

## Value

An ordered named list of codebook-1 records, with a columns data frame.

</div>

<div class="section level2">

## Details

This is a pure client operation. Prospective records explicitly mark
unresolved schemas; published records use only admitted release
metadata. Each column's `interoperability` record describes its concept
namespace, role, declared index-relative windows, CDM versions and
producing methods. Input concept selection is separate from the output
value's namespace. Vocabulary IDs stay unresolved without a declaration;
a standard CDM role does not certify the contents of a site's
vocabulary. Unversioned primitives report the recipe semantic version
and cached server package versions. Published CDM versions are copied
from connection metadata already held by the client; prospective or
older receipts explicitly remain unresolved.

</div>

</div>
