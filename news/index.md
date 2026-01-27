# Changelog

## quartor 0.1.0.9000 (development version)

- Removed [`spelling`](https://docs.ropensci.org/spelling/) and Quarto
  tabset functions. There are better alternatives available (see
  [`quartabs`](https://sayuks.github.io/quartabs/)).
- Added
  [`clean_quarto_render()`](https://danielvartan.github.io/quartor/reference/clean_quarto_render.md)
  function to remove auxiliary files and directories generated during
  Quarto rendering.
- Added
  [`get_value_between_tags()`](https://danielvartan.github.io/quartor/reference/get_value_between_tags.md),
  [`swap_value_between_files()`](https://danielvartan.github.io/quartor/reference/swap_value_between_files.md),
  and
  [`swap_value_between_tags()`](https://danielvartan.github.io/quartor/reference/swap_value_between_tags.md)
  functions to extract and swap text between specified tags in files.
- Added `bbt_write_quarto_bib` function to facilitate writing Quarto
  bibliography files from Zotero data.

## quartor 0.0.0.9000

- Added a `NEWS.md` file to track changes to the package.
