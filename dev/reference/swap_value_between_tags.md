# Swap value between tags

`swap_value_between_tags()` replaces the text located between specified
begin and end tags within a character vector or a file with a new value.

## Usage

``` r
swap_value_between_tags(
  x,
  value,
  begin_tag = "%:::% begin %:::%",
  end_tag = "%:::% end %:::%"
)
```

## Arguments

- x:

  A [`character`](https://rdrr.io/r/base/character.html) vector or a
  path to a file containing the text to modify.

- value:

  A [`character`](https://rdrr.io/r/base/character.html) vector or a
  function that returns the value to swap into the specified location.
  If a function is provided, it will be called with the current value
  between the specified begin and end tags.

- begin_tag:

  (optional) A [`character`](https://rdrr.io/r/base/character.html)
  string indicating the begin tag (default: `"%:::% begin %:::%"`).

- end_tag:

  (optional) A [`character`](https://rdrr.io/r/base/character.html)
  string indicating the end tag (default: `"%:::% end %:::%"`).

## Value

A [`character`](https://rdrr.io/r/base/character.html) vector with the
value between the specified begin and end tags replaced by the provided
value.

## See also

Other swap functions:
[`get_value_between_tags()`](https://danielvartan.github.io/quartor/dev/reference/get_value_between_tags.md),
[`swap_value_between_files()`](https://danielvartan.github.io/quartor/dev/reference/swap_value_between_files.md)

## Examples

``` r
x <- c(
  "This is some text.",
  "%:::% begin %:::%",
  "This is some old value.",
  "%:::% end %:::%",
  "This is some more text."
)

value_to_swap <- c(
  "This is the value to swap into the target file."
)

swap_value_between_tags(x, value_to_swap)
#> [1] "This is some text."                             
#> [2] "%:::% begin %:::%"                              
#> [3] "This is the value to swap into the target file."
#> [4] "%:::% end %:::%"                                
#> [5] "This is some more text."                        
```
