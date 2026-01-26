#' Swap value between tags
#'
#' @description
#'
#' `swap_value_between_tags()` replaces the text located between specified
#'  begin and end tags within a character vector or a file with a new value.
#'
#' @param x A [`character`][base::character()] vector or a path to a file
#'   containing the text to modify.
#' @param value A [`character`][base::character()] vector or a function that
#'   returns the value to swap into the specified location. If a function is
#'   provided, it will be called with the current value between the specified
#'   begin and end tags.
#' @inheritParams get_value_between_tags
#'
#' @return A [`character`][base::character()] vector with the value between the
#'   specified begin and end tags replaced by the provided value.
#'
#' @family swap functions
#' @export
#'
#' @examples
#' x <- c(
#'   "This is some text.",
#'   "%:::% begin %:::%",
#'   "This is some old value.",
#'   "%:::% end %:::%",
#'   "This is some more text."
#' )
#'
#' value_to_swap <- c(
#'   "This is the value to swap into the target file."
#' )
#'
#' swap_value_between_tags(x, value_to_swap)
swap_value_between_tags <- function(
  x,
  value,
  begin_tag = "%:::% begin %:::%",
  end_tag = "%:::% end %:::%"
) {
  checkmate::assert_character(x)
  checkmate::assert_multi_class(value, c("character", "function"))
  checkmate::assert_string(begin_tag)
  checkmate::assert_string(end_tag)

  if (length(x) == 1 && file.exists(x)) {
    x <- x |> readLines()
  }

  begin_index <- begin_tag |> grep(x)
  end_index <- end_tag |> grep(x)

  if (length(begin_index) == 0 || length(end_index) == 0) {
    cli::cli_abort("One or both of the tags were not found.")
  }

  if (!length(begin_index) == 1 || !length(end_index) == 1) {
    cli::cli_abort(
      paste0(
        "More than one tag with the same value was found. ",
        "Tags must be unique."
      )
    )
  }

  if (inherits(value, "function")) {
    value <- x[inbetween_integers(begin_index, end_index)] |> value()
  }

  x[seq(1, begin_index)] |>
    append(value) |>
    append(x[seq(end_index, length(x))])
}
