# Print micropraxis objects

Every micropraxis object prints a short summary rather than its full
contents. Classes without a print method of their own list each public
field, the elements you can read with `$`, along with its size or value.
Internal attributes, such as provenance, are not shown; use
[`provenance()`](https://micropraxis.github.io/micropraxis/dev/reference/provenance.md)
to see how an object was made.

Use `str(unclass(x))` to see the complete underlying list.

## Usage

``` r
# S3 method for class 'micropraxis'
print(x, ...)

# S3 method for class 'micropraxis_dataset_comparison'
print(x, ...)

# S3 method for class 'micropraxis_dataset'
print(x, ...)

# S3 method for class 'micropraxis_provenance'
print(
  x,
  ...,
  layout = c("pipeline", "steps"),
  argument_style = c("call", "compact", "full")
)

# S3 method for class 'micropraxis_taxonomy_grouping_summary'
print(x, ...)
```

## Arguments

- x:

  A micropraxis object to print.

- ...:

  Not used by the provenance method, where `layout` and `argument_style`
  must be named in full and anything else is an error.

- layout:

  Which layout to use when printing provenance. `"pipeline"` (the
  default) renders the steps as a single `|>` chain. `"steps"` renders
  them as a numbered list, one step per line, with the micropraxis
  version that ran each step.

- argument_style:

  How to render each step's arguments. `"call"` (the default) shows the
  original unevaluated call, e.g. variable names as written in the
  user's code. `"compact"` summarizes each evaluated argument value with
  an internal summarizer (e.g. `<10 x 5 matrix>`). `"full"` deparses the
  full evaluated argument value, with no truncation; this can produce
  very long output for large objects.

## Value

`x`, invisibly.
