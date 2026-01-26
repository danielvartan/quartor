#' Swap Value Between Files
#'
#' @description
#'
#' `swap_value_between_files()` swaps the text located between specified begin
#' and end tags within a source file and a target file. The value between the
#' tags in the source file is extracted and swapped into the target file.
#'
#' @param from A [`character`][base::character()] string indicating the path to
#'   the source file to extract the value from.
#' @param to A [`character`][base::character()] string indicating the path to
#'   the target file to swap the value into.
#' @inheritParams get_value_between_tags
#' @param value (optional) A [`character`][base::character()] vector or a
#'   function that returns the value to swap into the target file.
#'   If `NULL`, the value is extracted from the source file (default: `NULL`).
#' @param quarto_render (optional) A [`logical`][base::logical()] flag
#'   indicating whether to render the value using Quarto before swapping it into
#'   the target file. This is useful when the value contains Quarto syntax that
#'   needs to be processed (default: `FALSE`).
#' @param cite_method (optional) A [`character`][base::character()] string
#'   indicating the citation method to use when rendering with Quarto.
#'   Options are `"citeproc"`, `"biblatex"`, and `"natbib"`
#'   (default: `"biblatex"`).
#'
#' @return A [`invisible`][base::invisible()] `NULL`. The function is called for
#'   its side effect of modifying the target file.
#'
#' @family swap functions
#' @export
#'
#' @examples
#' from_content <- c(
#'   "Introductory text.",
#'   "%:::% begin %:::%",
#'   "This is the value to swap into the target file.",
#'   "%:::% end %:::%",
#'   "This is some more text."
#' )
#'
#' to_content <- c(
#'   "Introductory text.",
#'   "%:::% begin %:::%",
#'   "%:::% end %:::%",
#'   "This is some more text."
#' )
#'
#' from_file <- tempfile(fileext = ".txt")
#' to_file <- tempfile(fileext = ".txt")
#'
#' writeLines(from_content, from_file)
#' writeLines(to_content, to_file)
#'
#' swap_value_between_files(
#'   from = from_file,
#'   to = to_file
#' )
#'
#' readLines(to_file)
swap_value_between_files <- function(
  from,
  to,
  begin_tag = "%:::% begin %:::%",
  end_tag = "%:::% end %:::%",
  value = NULL,
  quarto_render = FALSE,
  cite_method = "biblatex"
) {
  checkmate::assert_string(from)
  checkmate::assert_file_exists(from, "r")
  checkmate::assert_string(to)
  checkmate::assert_file_exists(to, "rw")
  checkmate::assert_string(begin_tag)
  checkmate::assert_string(end_tag)
  checkmate::assert_multi_class(
    value,
    c("character", "function"),
    null.ok = TRUE
  )
  checkmate::assert_flag(quarto_render)
  checkmate::assert_choice(cite_method, c("citeproc", "biblatex", "natbib"))

  # nolint start: object_usage_linter.
  from_format <- to_format <- NULL
  # nolint end

  if (!identical(from, to) && is.null(value)) {
    value <- get_value_between_tags(
      x = from,
      begin_tag = begin_tag,
      end_tag = end_tag
    )
  }

  if (
    isTRUE(quarto_render) &&
      stringr::str_detect(from, "\\.tex$", negate = TRUE) &&
      stringr::str_detect(to, "\\.tex$")
  ) {
    value <- object_quarto_render(
      x = value,
      output_format = "latex",
      cite_method = cite_method
    )
  }

  swap_value_between_tags(
    x = to,
    value = value,
    begin_tag = begin_tag,
    end_tag = end_tag
  ) |>
    writeLines(to)

  invisible()
}
