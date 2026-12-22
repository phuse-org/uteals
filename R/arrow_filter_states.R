#' Arrow-aware `FilterStates` — builds filter UI per column
#'
#' @description
#' Replaces `DFFilterStates` for Arrow `Table`/`Dataset` objects.
#' When a user adds a filter variable, instead of collecting the entire dataset
#' into R, this class reads only that single column from Arrow via
#' `arrow_col_sample()` so `init_filter_state()` has exact type, choices, and
#' counts without materialising all other columns.
#'
#' @keywords internal
ArrowFilterStates <- R6::R6Class( # nolint: object_name_linter.
  classname = "ArrowFilterStates",
  inherit = utils::getFromNamespace("DFFilterStates", "teal.slice"),

  public = list(
    #' @description
    #' Initialise with an Arrow object and a zero-row schema data.frame.
    #'
    #' @param arrow_ds (`ArrowTabular` | `Dataset`) the Arrow source.
    #' @param schema_df (`data.frame`) zero-row data.frame with correct column types.
    #' @param data_reactive (`function(sid)`) returns the lazy Arrow object
    #'   filtered by everything except the filter identified by `sid`.
    #' @param dataname (`character(1)`) dataset name.
    #' @param datalabel (`character(1)`) optional label.
    #' @param keys (`character`) primary key column names.
    initialize = function(arrow_ds,
                          schema_df,
                          data_reactive = function(sid = "") NULL,
                          dataname,
                          datalabel = NULL,
                          keys = character(0)) {
      checkmate::assert_data_frame(schema_df, nrows = 0)
      private$arrow_ds <- arrow_ds
      # Pass zero-row schema_df to parent — gives correct column types for
      # get_supported_filter_varnames() and ui_add() without loading any data
      super$initialize(
        data = schema_df,
        data_reactive = data_reactive,
        dataname = dataname,
        datalabel = datalabel,
        keys = keys
      )
    },

    #' @description
    #' UI to add a filter variable.
    #'
    #' The parent method shows a "no rows" message for zero-row data. Here the
    #' data is always a zero-row schema, so only the columns are checked.
    #'
    #' @param id (`character(1)`) `shiny` module instance id.
    #' @return `shiny.tag`
    ui_add = function(id) {
      checkmate::assert_string(id)
      if (ncol(private$data) == 0L) {
        shiny::tags$div("dataset has no columns")
      } else {
        shiny::uiOutput(shiny::NS(id, "var_to_add_container"))
      }
    }
  ),

  private = list(
    arrow_ds = NULL,

    # Override set_filter_state_impl to build FilterState from a single Arrow
    # column instead of collecting the entire dataset.
    set_filter_state_impl = function(state, data, data_reactive) {
      shiny::isolate({
        if (length(state) == 0L) return(invisible(NULL))

        init_filter_state <- utils::getFromNamespace("init_filter_state", "teal.slice")
        init_filter_state_expr <- utils::getFromNamespace("init_filter_state_expr", "teal.slice")

        slices_hashed <- vapply(state, `[[`, character(1L), "id")
        if (any(duplicated(slices_hashed))) {
          stop("Duplicate teal_slice ids: specify different 'id' when calling teal_slice")
        }

        state_list <- private$state_list_get()
        lapply(state, function(slice) {
          state_id <- slice$id
          if (state_id %in% names(state_list)) {
            state_list[[state_id]]$set_state(slice)
          } else if (inherits(slice, "teal_slice_expr")) {
            fstate <- init_filter_state_expr(slice)
            private$state_list_push(x = fstate, state_id = state_id)
          } else {
            col <- slice$varname
            x_vec <- private$arrow_col_sample(col)
            fstate <- init_filter_state(
              x = x_vec,
              # Exclude this card's own filter, and read only its column.
              x_reactive = if (identical(private$count_type, "none")) {
                shiny::reactive(NULL)
              } else {
                shiny::reactive(private$arrow_col_sample(col, data_reactive(state_id)))
              },
              slice = slice,
              extract_type = character(0)
            )
            private$state_list_push(x = fstate, state_id = state_id)
          }
        })
        invisible(NULL)
      })
    },

    # shortcut: pulls full filter column so teal.slice countsmax is exact, switch to Arrow count/min-max if filter
    # columns exceed memory.
    arrow_col_sample = function(col, arrow_obj = private$arrow_ds) {
      col_vec <- dplyr::collect(dplyr::select(arrow_obj, dplyr::all_of(col)))[[col]]
      type_cl <- class(arrow::schema(private$arrow_ds)[[col]]$type)[1]

      # Categorical: return as character so type matches x_reactive
      if (type_cl %in% c("Utf8", "LargeUtf8", "DictionaryType", "BooleanType")) {
        return(as.character(col_vec))
      }

      col_vec
    }
  )
)
