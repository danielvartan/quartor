# Scan citations and write a bibliography file for a whole R project

**\[maturing\]**

`bbt_write_quarto_bib()` write a bibliography file scanning all citation
keys in a R project.

Different from
[`bbt_write_bib()`](https://rdrr.io/pkg/rbbt/man/bbt_write_bib.html),
this function scans all files in a project directory and subdirectories
for citation keys, ensuring that all citations are included in the
bibliography file.

## Usage

``` r
bbt_write_quarto_bib(
  bib_file = here::here("references.json"),
  dir = c("", "qmd", "tex"),
  pattern = "\\.qmd$|\\.tex$",
  ignore = NULL,
  translator = rbbt::bbt_guess_translator(bib_file),
  library_id = getOption("rbbt.default.library_id", 1),
  overwrite = TRUE,
  filter = identity,
  wd = here::here()
)
```

## Arguments

- bib_file:

  (Optional) A [`character`](https://rdrr.io/r/base/character.html)
  string with the path to the bibliography file (Default:
  `here::here("references.json")`).

- dir:

  (Optional) A [`character`](https://rdrr.io/r/base/character.html)
  vector indicating the directories to scan for citation keys (Default:
  `c("", "qmd", "tex")`).

- pattern:

  (Optional) A [`character`](https://rdrr.io/r/base/character.html)
  string with a regular expression to match files to scan for citation
  keys (Default: `"\.qmd$|\.tex$"`).

- ignore:

  (Optional) A [`character`](https://rdrr.io/r/base/character.html)
  string with a regular expression to match files to ignore when
  scanning for citation keys (Default: `NULL`).

- translator:

  (Optional) A [`character`](https://rdrr.io/r/base/character.html)
  string with the name of the translator to use when writing the
  bibliography file. The available translators are: `json` (CSL-JSON),
  `biblatex`, `bibtex` (BibLaTeX), and `yaml` (CSL YAML). CSL-JSON is
  recommended if users are not specifically using a LaTeX citation
  processor. See
  [`bbt_write_bib()`](https://rdrr.io/pkg/rbbt/man/bbt_write_bib.html)
  for more details (Default: `rbbt::bbt_guess_translator(bib_file)`).

- library_id:

  (Optional) A [`numeric`](https://rdrr.io/r/base/numeric.html) integer
  with the Zotero library ID to use when writing the bibliography file.
  See
  [`bbt_write_bib()`](https://rdrr.io/pkg/rbbt/man/bbt_write_bib.html)
  for more details (Default: `getOption("rbbt.default.library_id", 1)`).

- overwrite:

  (Optional) A [`logical`](https://rdrr.io/r/base/logical.html) flag
  indicating whether to overwrite the bibliography file if it already
  exists (Default: `TRUE`).

- filter:

  (Optional) A [`function`](https://rdrr.io/r/base/function.html) to
  filter the bibliography entries before writing the bibliography file.
  See
  [`bbt_write_bib()`](https://rdrr.io/pkg/rbbt/man/bbt_write_bib.html)
  for more details (Default: `identity`).

- wd:

  (Optional) A [`character`](https://rdrr.io/r/base/character.html)
  string with the path to the working directory (Default:
  [`here::here()`](https://here.r-lib.org/reference/here.html)).

## Value

An invisible `NULL`. This function is used for its side effect.

## Details

### Better BibTeX

To use this function, you must have the BetterBibTeX
([BBT](https://retorque.re/zotero-better-bibtex/)) extension installed
in your Zotero. Zotero must be open and running when you execute this
function.

### Note

(2025-03-10) Unfortunately, the author of the `rbbt` package has not yet
merged a [crucial pull
request](https://github.com/paleolimbot/rbbt/pull/48) into the package
repository. If you encounter problems with this function, please try
downloading and installing this `rbbt` fork:
<https://github.com/wmoldham/rbbt>. You can install it using the
following code:

    remotes::install_github("wmoldham/rbbt")

## Examples

``` r
if (FALSE) { # \dontrun{
  bbt_write_quarto_bib(
    bib_file = "references.bib",
    dir = c("", "qmd", "tex"),
    pattern = c("\\.qmd$|\\.tex$"),
    wd = here::here()
 )
} # }
```
