#' Clean Quarto Render Artifacts
#'
#' @description
#'
#' `clean_quarto_render()` deletes auxiliary files and directories generated
#' during the Quarto rendering process. This helps to keep the project directory
#' clean and organized.
#'
#' @param file (optional) A [`character`][base::character()] vector indicating
#'   specific files to delete (default: `NULL`).
#' @param dir (optional) A [`character`][base::character()] vector indicating
#'   specific directories to delete (default: `NULL`).
#' @param ext (optional) A [`character`][base::character()] vector indicating
#'   file extensions of files to delete
#'   (default: `c("aux", "cls", "loa", "log")`).
#' @param ignore (optional) A [`character`][base::character()] vector of
#'   patterns to ignore when deleting files (default: `NULL`).
#' @param wd (optional) A [`character`][base::character()] string indicating the
#'   working directory (default: `here::here()`).
#'
#' @return A [`invisible`][base::invisible()] `NULL`. The function is called for
#'   its side effect of modifying the target file.
#'
#' @family utility functions
#' @export
#'
#' @examples
#' \dontrun{
#'   library(here)
#'
#'   clean_quarto_render(
#'     file = c("temp.aux", "temp.log"),
#'     dir = c("temp_dir"),
#'     ext = c("aux", "log"),
#'     ignore = c("important.log"),
#'     wd = here()
#'   )
#' }
clean_quarto_render <- function(
  file = NULL,
  dir = NULL,
  ext = c("aux", "cls", "loa", "log"),
  ignore = NULL,
  wd = here::here()
) {
  checkmate::assert_string(wd)
  checkmate::assert_directory_exists(wd)
  checkmate::assert_character(file, null.ok = TRUE)
  checkmate::assert_character(dir)
  checkmate::assert_character(ext, null.ok = TRUE)
  checkmate::assert_character(ignore, null.ok = TRUE)

  ext_files <- list.files(
    wd,
    pattern = paste0("\\.", ext, "$", collapse = "|")
  )

  if (!length(ext_files) == 0) {
    file <- file |> append(ext_files)
  }

  if (!is.null(ignore)) {
    file <- file |> stringr::str_subset(ignore, negate = TRUE)
  }

  for (i in file) {
    if (checkmate::test_file_exists(file.path(wd, i))) {
      fs::file_delete(i)
    }
  }

  for (i in dir) {
    if (checkmate::test_directory_exists(file.path(wd, i))) {
      fs::file_delete(i)
    }
  }

  invisible()
}
