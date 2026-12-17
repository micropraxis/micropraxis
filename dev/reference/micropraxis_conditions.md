# Conditions signalled by micropraxis

micropraxis signals its errors, warnings and messages as classed
conditions. Catch them by class with
[`tryCatch()`](https://rdrr.io/r/base/conditions.html) or
[`withCallingHandlers()`](https://rdrr.io/r/base/conditions.html), or
test for them with the `class` argument of
[`testthat::expect_error()`](https://testthat.r-lib.org/reference/expect_error.html)
and its relatives.

The class names are part of the package's API; handle conditions by
class. Every condition has the standard `message` and `call` fields, and
some carry extra fields with details of the problem. All of these fields
describe the problem for a reader, not for code, and may change in any
release, so don't parse or depend on them.

## Errors

Every micropraxis error inherits from `micropraxis_error`, then `error`
and `condition`. Catch `micropraxis_error` to handle all of them. The
classes below don't inherit from each other, so each error has exactly
one of them. In particular, a dataset in the wrong state or an object of
the wrong class is a state or dispatch error, not an argument error.

- `micropraxis_argument_error`: an argument is invalid. It breaks a
  documented requirement that is checked before any computation, for
  example a formula naming variables that aren't in the sample data, or
  a count table with negative values.

- `micropraxis_data_error`: the arguments are valid, but the method
  cannot produce a result for these particular data, which only shows
  once the computation runs. For example,
  [`pca()`](https://micropraxis.github.io/micropraxis/dev/reference/pca.md)
  on data with zero total variance, or a mixed-effects model in
  [`linda()`](https://micropraxis.github.io/micropraxis/dev/reference/linda.md)
  that fails to converge for a feature. The remedy is to reconsider the
  data or the model, not the call.

- `micropraxis_state_error`: the data is in the wrong state for the
  operation, for example Aitchison distance on data that isn't CLR
  transformed.

- `micropraxis_version_error`: the object was created by a different
  major version of micropraxis than the one installed, so it can't be
  used.

- `micropraxis_dispatch_error`: a generic was called on an object it has
  no method for.

- `micropraxis_internal_error`: an internal check failed. This is a bug
  in micropraxis, so please report it.

## Warnings and messages

- `micropraxis_warning` inherits from `warning` and `condition`.

- `micropraxis_message` inherits from `message` and `condition`.
  Messages shown when the package is attached also inherit from
  `packageStartupMessage`, between `micropraxis_message` and `message`,
  so
  [`suppressPackageStartupMessages()`](https://rdrr.io/r/base/message.html)
  silences them.

Conditions don't inherit from `micropraxis`, which is reserved for the
package's data and result objects (see
[micropraxis_classes](https://micropraxis.github.io/micropraxis/dev/reference/micropraxis_classes.md)).
So `inherits(x, "micropraxis")` is `FALSE` for a caught condition.

## Examples

``` r
tryCatch(
  shannon(1:3, log_base = 2),
  micropraxis_dispatch_error = function(e) "shannon() needs a dataset"
)
#> [1] "shannon() needs a dataset"
```
