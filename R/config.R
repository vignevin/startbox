#' Excel sheet name mapping
#'
#' Internal mapping between the logical sheet keys used in the package code
#' and the actual sheet names expected in the Excel trial files.
#' To rename a sheet expected in the Excel files, edit the value here
#' (only one place to change).
#'
#' @format A named list:
#' - `plot`: plot description sheet (default `"placette"`)
#' - `moda`: treatment/modality description sheet (default `"modalite"`)
#' - `data`: observation data sheet (default `"data"`)
#' - `log`: traceability log sheet (default `"log"`)
#'
#' @keywords internal
#' @noRd
SHEET_NAMES <- list(
  plot = "placette",
  moda = "modalite",
  data = "data",
  log  = "log"
)

#' Get the Excel sheet name for a logical key
#'
#' @param key One of the names of `SHEET_NAMES` (`"plot"`, `"moda"`, `"data"`, `"log"`).
#'
#' @return A single character string: the sheet name expected in the Excel file.
#'
#' @keywords internal
#' @noRd
sheet_name <- function(key) {
  if (!is.character(key) || length(key) != 1 || !key %in% names(SHEET_NAMES)) {
    stop(
      "Unknown sheet key '", paste(key, collapse = ", "), "'. Valid keys: ",
      paste(names(SHEET_NAMES), collapse = ", "), ".",
      call. = FALSE
    )
  }
  SHEET_NAMES[[key]]
}
