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
#' Place this as the **first** entry in a module's `transformators` list,
#' followed by any wrangling transformators, then optionally
#' `evict_arrow_transformator()` last.
#'
#' @param datasets (`character`) names of the datasets this module needs, e.g.
#'   `c("ADSL", "ADAE")`. Only these are collected. Defaults to `NULL` which
#'   falls back to collecting all Arrow objects in scope.
#' @param on_collect Optional callback `function(name, nrow, mb)` called after
#'   each collect. Use to drive live memory tracking UI.
#'
#' @return A `teal_transform_module`.
#'
#' @export
collect_arrow_transformator <- function(datasets = NULL, on_collect = NULL) {
  checkmate::assert_character(datasets, null.ok = TRUE, any.missing = FALSE)
  checkmate::assert_function(on_collect, null.ok = TRUE)
  teal::teal_transform_module(
    label = "Collect Arrow",
    ui    = NULL,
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

          if (length(arrow_names) == 0L) return(td)

          collect_code <- paste(
            vapply(arrow_names, function(nm) {
              # Check if column selection is registered for this dataset.
              # If so, inject dplyr::select() before collect() — Arrow reads
              # only those columns from the parquet file (column pushdown).
              cols <- if (exists(nm, envir = .arrow_select_columns, inherits = FALSE))
                get(nm, envir = .arrow_select_columns)
              else
                NULL

              if (!is.null(cols)) {
                col_str <- paste0('"', cols, '"', collapse = ", ")
                sprintf(
                  "%s <- %s %%>%% dplyr::select(dplyr::any_of(c(%s))) %%>%% dplyr::collect()",
                  nm, nm, col_str
                )
              } else {
                sprintf("%s <- dplyr::collect(%s)", nm, nm)
              }
            }, character(1L)),
            collapse = "\n"
          )
          td <- teal.code::eval_code(td, collect_code)

          if (!is.null(on_collect) || length(ls(.arrow_collect_callbacks)) > 0L) {
            for (nm in arrow_names) {
              df <- td[[nm]]
              mb <- as.numeric(object.size(df)) / 1e6
              if (!is.null(on_collect)) on_collect(nm, nrow(df), mb)
              if (exists(nm, envir = .arrow_collect_callbacks, inherits = FALSE))
                get(nm, envir = .arrow_collect_callbacks)(nm, nrow(df), mb)
            }
          }
          td
        })
      })
    }
  )
}
