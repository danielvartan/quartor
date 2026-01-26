# Get Value Between Tags

`get_value_between_tags()` extracts and returns the text located between
specified begin and end tags within a character vector or a file.

## Usage

``` r
get_value_between_tags(
  x,
  begin_tag = "%:::% begin %:::%",
  end_tag = "%:::% end %:::%"
)
```

## Arguments

- x:

  A [`character`](https://rdrr.io/r/base/character.html) vector or a
  path to a file containing the text to extract the value from.

- begin_tag:

  (optional) A [`character`](https://rdrr.io/r/base/character.html)
  string indicating the begin tag (default: `"%:::% begin %:::%"`).

- end_tag:

  (optional) A [`character`](https://rdrr.io/r/base/character.html)
  string indicating the end tag (default: `"%:::% end %:::%"`).

## Value

A [`character`](https://rdrr.io/r/base/character.html) vector containing
the text located between the specified begin and end tags.

## See also

Other swap functions:
[`swap_value_between_files()`](https://danielvartan.github.io/quartor/dev/reference/swap_value_between_files.md),
[`swap_value_between_tags()`](https://danielvartan.github.io/quartor/dev/reference/swap_value_between_tags.md)

## Examples

``` r
x <- c(
  "This is some text.",
  "%:::% begin %:::%",
  "This is one of the value to extract.",
  "This is another value to extract.",
  "%:::% end %:::%",
  "This is some more text."
)

get_value_between_tags(x)
#> [1] "This is one of the value to extract."
#> [2] "This is another value to extract."   
```
