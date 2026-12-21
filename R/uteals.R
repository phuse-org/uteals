#' Decorators and transformators for `teal` modules.
#'
#' Provides decorator and transformator modules
#' for `teal` modules.
#' @importFrom jsonlite base64_enc read_json
#' @importFrom teal.reporter Reporter
#' @importFrom zip zip
"_PACKAGE"

# Package-level callback registry: named list of functions, one per dataset.
# ArrowFilteredDataset fires these after every collect().
# Register via register_arrow_collect_callback().
.arrow_collect_callbacks <- new.env(parent = emptyenv())

# Package-level column selection registry: named list of character vectors.
# ArrowFilteredDataset applies dplyr::select() before collect() when set.
# Register via register_arrow_select_columns().
.arrow_select_columns <- new.env(parent = emptyenv())

#' Register a callback fired after each Arrow collect
#'
#' @description `r lifecycle::badge("experimental")`
#'
#' Registers a `function(name, nrow, mb)` that `ArrowFilteredDataset` calls
#' after every `dplyr::collect()`. Use this to drive reactive UI elements
#' (e.g. a live memory banner) from outside the teal module hierarchy.
#'
#' @param dataname (`character(1)`) dataset name, e.g. `"ADSL"`.
#' @param callback (`function`) with signature `function(name, nrow, mb)`.
#'
#' @export
register_arrow_collect_callback <- function(dataname, callback) {
  checkmate::assert_string(dataname)
  checkmate::assert_function(callback)
  assign(dataname, callback, envir = .arrow_collect_callbacks)
  invisible(NULL)
}

#' Register columns to select before Arrow collect
#'
#' @description `r lifecycle::badge("experimental")`
#'
#' Registers a character vector of column names that `ArrowFilteredDataset`
#' will pass to `dplyr::select()` before `dplyr::collect()`. Key columns
#' (join keys) are always retained regardless of what is registered here.
#' This pushes column pruning into Parquet so only the needed columns are
#' read from disk and materialised into R memory.
#'
#' @param dataname (`character(1)`) dataset name, e.g. `"ADAE"`.
#' @param columns (`character`) column names to retain.
#'
#' @export
register_arrow_select_columns <- function(dataname, columns) {
  checkmate::assert_string(dataname)
  checkmate::assert_character(columns, min.len = 1L, any.missing = FALSE)
  assign(dataname, columns, envir = .arrow_select_columns)
  invisible(NULL)
}

# nrow() S3 methods for Arrow types — required so teal.slice treats Arrow
# datasets as supported and can display obs counts in the filter panel.

#' @export
nrow.ArrowTabular <- function(x) as.integer(x$num_rows)  # nolint

#' @export
nrow.Dataset <- function(x) as.integer(x$num_rows)  # nolint
