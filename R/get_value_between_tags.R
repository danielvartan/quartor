#' Get Value Between Tags
#'
#' @description
#'
#' `get_value_between_tags()` extracts and returns the text located between
#' specified begin and end tags within a character vector or a file.
#'
#' @param x A [`character`][base::character()] vector or a path to a file
#'   containing the text to extract the value from.
#' @param begin_tag (optional) A [`character`][base::character()] string
#'   indicating the begin tag (default: `"%:::% begin %:::%"`).
#' @param end_tag (optional) A [`character`][base::character()] string
#'   indicating the end tag (default: `"%:::% end %:::%"`).
#'
#' @return A [`character`][base::character()] vector containing the text located
#'   between the specified begin and end tags.
#'
#' @family swap functions
#' @export
#'
#' @examples
#' x <- c(
#'   "This is some text.",
#'   "%:::% begin %:::%",
#'   "This is one of the value to extract.",
#'   "This is another value to extract.",
#'   "%:::% end %:::%",
#'   "This is some more text."
#' )
#'
#' get_value_between_tags(x)
get_value_between_tags <- function(
  x,
  begin_tag = "%:::% begin %:::%",
  end_tag = "%:::% end %:::%"
) {
  checkmate::assert_character(x)
  checkmate::assert_string(begin_tag)
  checkmate::assert_string(end_tag)

  if (length(x) == 1 && file.exists(x)) {
    x <- x |> readLines()
  }

  begin_index <- begin_tag |> grep(x)
  end_index <- end_tag |> grep(x)

  if (length(begin_index) == 0 || length(end_index) == 0) {
    cli::cli_abort(
      "One or both of the tags were not found."
    )
  }

  if (!length(begin_index) == 1 || !length(end_index) == 1) {
    cli::cli_abort(
      paste0(
        "More than one tag with the same value was found. ",
        "Tags must be unique."
      )
    )
  }

  x[inbetween_integers(begin_index, end_index)]
}
