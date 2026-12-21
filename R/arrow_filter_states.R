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
    #' @param data_reactive (`function(sid)`) passed to parent.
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
      private$arrow_data_reactive <- data_reactive
      # Pass zero-row schema_df to parent — gives correct column types for
      # get_supported_filter_varnames() and ui_add() without loading any data
      super$initialize(
        data = schema_df,
        data_reactive = data_reactive,
        dataname = dataname,
        datalabel = datalabel,
        keys = keys
      )
    }
  ),

  private = list(
    arrow_ds = NULL,
    arrow_data_reactive = NULL,

    # Override set_filter_state_impl to build FilterState from a single Arrow
    # column instead of collecting the entire dataset.
    set_filter_state_impl = function(state, data, data_reactive) {
      shiny::isolate({
        if (length(state) == 0L) return(invisible(NULL))

        init_filter_state <- utils::getFromNamespace("init_filter_state", "teal.slice")
        init_filter_state_expr <- utils::getFromNamespace("init_filter_state_expr", "teal.slice")

        slices_hashed <- vapply(state, `[[`, character(1L), "id")
        if (any(duplicated(slices_hashed))) {
          stop("Duplicate teal_slice ids — specify different 'id' when calling teal_slice")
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
            .col <- col
            .dr <- private$arrow_data_reactive
            .is_cat <- is.character(x_vec)
            fstate <- init_filter_state(
              x = x_vec,
              x_reactive = shiny::reactive({
                df <- .dr("")
                if (is.null(df)) return(NULL)
                col_data <- df[[.col]]
                if (is.null(col_data)) return(NULL)
                if (.is_cat) as.character(col_data) else col_data
              }),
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
    arrow_col_sample = function(col) {
      col_vec <- dplyr::collect(dplyr::select(private$arrow_ds, dplyr::all_of(col)))[[col]]
      type_cl <- class(arrow::schema(private$arrow_ds)[[col]]$type)[1]

      # Categorical: return as character so type matches x_reactive
      if (type_cl %in% c("Utf8", "LargeUtf8", "DictionaryType", "BooleanType")) {
        return(as.character(col_vec))
      }

      col_vec
    }
  )
)
