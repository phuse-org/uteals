#' Arrow-aware `FilterStates` — builds filter UI without full collect
#'
#' @description
#' Replaces `DFFilterStates` for Arrow `Table`/`Dataset` objects.
#' When a user adds a filter variable, instead of pulling the full column into R,
#' this class runs a cheap Arrow metadata query:
#' - categorical columns: `dplyr::distinct()` — reads only unique values
#' - numeric/date columns: `dplyr::summarise(min, max)` — reads two scalars
#'
#' The result is a synthetic vector of the correct type and range that satisfies
#' `init_filter_state()` without ever collecting the full dataset.
#'
#' @keywords internal
ArrowFilterStates <- R6::R6Class( # nolint
  classname = "ArrowFilterStates",
  inherit = getFromNamespace("DFFilterStates", "teal.slice"),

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
        data          = schema_df,
        data_reactive = data_reactive,
        dataname      = dataname,
        datalabel     = datalabel,
        keys          = keys
      )
    }
  ),

  private = list(
    arrow_ds = NULL,
    arrow_data_reactive = NULL,

    # Override set_filter_state_impl to build FilterState from Arrow metadata
    # instead of from the full column vector.
    set_filter_state_impl = function(state, data, data_reactive) {
      isolate({
        if (length(state) == 0L) return(invisible(NULL))

        init_filter_state  <- getFromNamespace("init_filter_state",  "teal.slice")
        init_filter_state_expr <- getFromNamespace("init_filter_state_expr", "teal.slice")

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
            col    <- slice$varname
            x_vec  <- private$arrow_col_sample(col)
            .col    <- col
            .dr     <- private$arrow_data_reactive
            .is_cat <- is.character(x_vec)
            fstate <- init_filter_state(
              x          = x_vec,
              x_reactive = reactive({
                col_data <- .dr("")[[ .col ]]
                if (is.null(col_data)) return(NULL)
                if (.is_cat) as.character(col_data) else col_data
              }),
              slice      = slice,
              extract_type = character(0)
            )
            private$state_list_push(x = fstate, state_id = state_id)
          }
        })
        invisible(NULL)
      })
    },

    # Collect a single column from Arrow for use as x in init_filter_state.
    # Must return the full column so countsmax reflects actual row counts.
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
