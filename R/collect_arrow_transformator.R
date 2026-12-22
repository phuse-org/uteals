# Package-level column selection registry: named list of character vectors.
# collect_arrow_transformator() applies dplyr::select() before dplyr::collect()
# when set. Register via register_arrow_select_columns().
.arrow_select_columns <- new.env(parent = emptyenv())

#' Register columns to select before Arrow collect
#'
#' @description `r lifecycle::badge("experimental")`
#'
#' Registers a character vector of column names that
#' `collect_arrow_transformator()` will pass to `dplyr::select()` before
#' `dplyr::collect()`. Key columns (join keys) are always retained regardless
#' of what is registered here. This pushes column pruning into Parquet so only
#' the needed columns are read from disk and materialised into R memory.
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

# Return join key column names referencing dataset `nm` inside `teal_data`.
.get_join_key_cols <- function(td, nm) {
  if (!requireNamespace("teal.data", quietly = TRUE) || !inherits(td, "teal_data")) {
    return(character(0))
  }
  jk <- teal.data::join_keys(td)
  if (length(jk) == 0L || is.null(jk[[nm]])) {
    return(character(0))
  }
  unique(unlist(lapply(jk[[nm]], names), use.names = FALSE))
}

#' Transformer that collects Arrow objects just before module use
#'
#' @description `r lifecycle::badge("experimental")`
#'
#' A `teal_transform_module` that calls `dplyr::collect()` on Arrow datasets
#' declared in `datasets`, converting them to `data.frame`s that standard teal
#' modules can consume. Only the named datasets are collected — all other Arrow
#' objects in `teal_data` remain lazy, preserving memory for datasets belonging
#' to other modules that have not yet been opened.
#'
#' When columns are registered via [register_arrow_select_columns()], this
#' transformator injects `dplyr::select(dplyr::any_of(...))` before
#' `dplyr::collect()`, automatically retaining join keys from `td`.
#'
#' Place this as the **first** entry in a module's `transformators` list.
#'
#' @param datasets (`character`) names of the datasets this module needs, e.g.
#'   `c("ADSL", "ADAE")`. Only these are collected. Defaults to `NULL` which
#'   falls back to collecting all Arrow objects in scope.
#' @param on_collect Optional session-scoped callback `function(name, nrow, mb)`
#'   called after each collect. Use to drive live memory tracking UI.
#'
#' @return A `teal_transform_module`.
#'
#' @export
collect_arrow_transformator <- function(datasets = NULL,
                                        on_collect = NULL) {
  checkmate::assert_character(datasets, null.ok = TRUE, any.missing = FALSE)
  checkmate::assert_function(on_collect, null.ok = TRUE)

  teal::teal_transform_module(
    label = "Collect Arrow",
    ui = NULL,
    server = function(id, data) {
      shiny::moduleServer(id, function(input, output, session) {
        shiny::reactive({
          td <- data()

          candidates <- if (!is.null(datasets)) {
            intersect(datasets, names(td))
          } else {
            names(td)
          }

          arrow_names <- Filter(
            function(nm) inherits(td[[nm]], c("ArrowTabular", "Dataset", "arrow_dplyr_query")),
            candidates
          )

          if (length(arrow_names) == 0L) {
            return(td)
          }

          collect_code <- paste(
            vapply(arrow_names, function(nm) {
              cols <- if (exists(nm, envir = .arrow_select_columns, inherits = FALSE)) {
                get(nm, envir = .arrow_select_columns)
              } else {
                NULL
              }

              if (!is.null(cols)) {
                keep <- unique(c(cols, .get_join_key_cols(td, nm)))
                col_str <- paste(vapply(keep, deparse1, character(1L)), collapse = ", ")
                sprintf(
                  "%s <- %s |> dplyr::select(dplyr::any_of(c(%s))) |> dplyr::collect()",
                  nm, nm, col_str
                )
              } else {
                sprintf("%s <- dplyr::collect(%s)", nm, nm)
              }
            }, character(1L)),
            collapse = "\n"
          )
          td <- teal.code::eval_code(td, collect_code)

          if (is.function(on_collect)) {
            for (nm in arrow_names) {
              df <- td[[nm]]
              mb <- as.numeric(utils::object.size(df)) / 1e6
              # isolate: values read by the callback must not trigger a re-collect
              shiny::isolate(on_collect(nm, nrow(df), mb))
            }
          }
          td
        })
      })
    }
  )
}
