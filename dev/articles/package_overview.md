# Package Overview

``` r

library(micropraxis)
```

## Non-Public Functions & Methods

You should generally only use functions that are exported and included
in the public API of the package.

There is no way to prevent you from doing something like this:

``` r

invalid_alpha_object <- micropraxis:::new_alpha(
  values = letters,
  method = "my cool method",
  provenance = 1234
)
invalid_alpha_object
#> A micropraxis_alpha object with fields:
#>   $values  <character, length 26>
#>   $method  "my cool method"
```

However, that `alpha` object breaks all of the package’s invariants. To
illustrate this, we can use another internal function `validate_alpha`,
which checks a bunch of internal invariants that this class should
uphold.

``` r

invalid_alpha_object |> micropraxis:::validate_alpha()
```

While we only show this one example, you should consider it a general
rule: don’t use non-public functions or methods!
