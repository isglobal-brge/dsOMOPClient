<div id="main" class="col-md-9" role="main">

# Generate a unique temporary symbol name

<div class="ref-description section level2">

Creates a random symbol by appending six alphanumeric characters to the
given prefix, separated by a dot. Used to create unique server-side
variable names that avoid collisions across sessions.

</div>

<div class="section level2">

## Usage

<div class="sourceCode">

``` r
.generate_symbol(prefix = "dsO")
```

</div>

</div>

<div class="section level2">

## Arguments

-   prefix:

    Character; prefix for the generated symbol.

</div>

<div class="section level2">

## Value

Character; a unique symbol string (e.g., `"dsO.aB3xZq"`).

</div>

</div>
