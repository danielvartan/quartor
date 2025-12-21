# # Helper
#
# file <- tcltk::tk_choose.files()
#
# file |> (bbt_detect_citations)

# Adapted from:
# https://github.com/paleolimbot/rbbt/blob/master/R/detect-citations.R
bbt_detect_citations <- function(
  path = rbbt::bbt_guess_citation_context(),
  locale = readr::default_locale()
) {
  checkmate::assert_file_exists(path, "r")
  checkmate::assert_class(locale, "locale")

  path |>
    vapply(
      readr::read_file,
      locale = locale,
      FUN.VALUE = character(1)
    ) |>
    bbt_detect_citations_chr()
}

# Adapted from:
# https://github.com/paleolimbot/rbbt/blob/master/R/detect-citations.R
bbt_detect_citations_chr <- function(text) {
  checkmate::assert_character(text)

  # R CMD Check variable bindings fix (see <https://bit.ly/3z24hbU>)
  # nolint start: object_usage_linter.
  . <- NULL
  # nolint end

  # fmt: skip
  bbt_types <- c(
    "article", "artwork", "audio", "bibnote", "book", "mvbook", "inbook",
    "bookinbook", "suppbook", "booklet", "conference", "collection",
    "mvcollection", "incollection", "suppcollection", "commentary", "dataset",
    "electronic", "image", "inproceedings", "jurisdiction", "legislation",
    "legal", "letter", "manual", "mastersthesis", "misc", "movie", "music",
    "online", "patent", "performance", "periodical", "suppperiodical",
    "phdthesis", "proceedings", "mvproceedings", "inproceedings", "reference",
    "mvreference", "inreference", "report", "review", "set", "software",
    "standard", "techreport", "thesis", "unpublished", "video", "xdata"
  )

  # fmt: skip
  quarto_types <- c(
    "cnj-", "cor-", "def-", "eq-", "exm-", "exr-", "fig-", "lem-", "lst-",
    "prp-", "sec-", "tbl-", "thm-"
  )

  pattern <-
    paste0(
      c(
        "(?<=@)[a-zA-Z0-9_\\.\\-:]+[a-zA-Z0-9]",
        "(?<=cite\\{)[a-zA-Z0-9_\\.\\-:]+[a-zA-Z0-9]"
        # "(?<=cite\\{).+(?=\\})".
      ),
      collapse = "|"
    )

  text |>
    paste0(collapse = "\n") |>
    # Don't include text in code chunks
    stringr::str_remove_all("\n```\\{.+?\\}.+?\r?\n```") |>
    # Don't include text in in-line R code
    stringr::str_remove_all("\\`r.+?\\`") |>
    # Don't include email addresses
    stringr::str_remove_all(
      "[a-zA-Z0-9_.+-]+@[a-zA-Z0-9-]+\\.[a-zA-Z0-9-.]+"
    ) |>
    # Don't include inline markdown URLs
    stringr::str_remove_all("\\(http.+?\\)|<http.+?>") |>
    stringr::str_match_all(
      stringr::regex(pattern, multiline = TRUE, dotall = TRUE)
    ) |>
    magrittr::extract2(1) |>
    magrittr::extract(, 1, drop = TRUE) |>
    unique() %>%
    magrittr::extract(!tolower(.) %in% bbt_types) |>
    stringr::str_subset(
      paste0("^", quarto_types, collapse = "|"),
      negate = TRUE
    )
}
