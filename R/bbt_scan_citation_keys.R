bbt_scan_citation_keys <- function(
  dir = c("", "qmd", "tex"),
  pattern = "\\.qmd$|\\.tex$",
  ignore = NULL,
  locale = readr::default_locale(),
  wd = here::here()
) {
  checkmate::assert_string(wd)
  checkmate::assert_directory_exists(wd)
  checkmate::assert_character(dir)
  checkmate::assert_string(pattern)
  checkmate::assert_string(ignore, null.ok = TRUE)
  checkmate::assert_class(locale, "locale")

  for (i in seq_along(dir)) {
    if (!dir.exists(file.path(wd, dir[i]))) {
      dir <- dir[-i]
    }
  }

  if (length(dir) == 0) {
    cli::cli_abort(
      "No valid directories found to scan for citation keys."
    )
  }

  out <-
    dir |>
    lapply(function(x) {
      setdiff(
        list.files(file.path(wd, x), full.names = TRUE),
        list.dirs(file.path(wd, x), recursive = FALSE, full.names = TRUE)
      ) |>
        stringr::str_subset(pattern)
    }) |>
    unlist() |>
    bbt_detect_citations(locale = locale)

  if (!is.null(ignore)) {
    out |> stringr::str_subset(ignore, negate = TRUE)
  } else {
    out
  }
}
