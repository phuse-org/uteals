#' Simple demographics summary module with Arrow pushdown support
#'
#' @description `r lifecycle::badge("experimental")`
#'
#' A `teal` module that renders a demographics summary table using `tern`.
#' Uses [collect_arrow_transformator()] so it works with Arrow-backed datasets
#' without relying on `teal.transform`'s merge machinery.
#'
#' @param label (`character(1)`) module tab label.
#' @param dataname (`character(1)`) dataset name (e.g. `"ADSL"`).
#' @param arm_var (`character(1)`) column to split columns by.
#' @param sum_vars (`character`) variables to summarise.
#'
#' @return A `teal_module`.
#' @export
tm_t_demog <- function(label    = "Demographics",
                       dataname = "ADSL",
                       arm_var  = "ARM",
                       sum_vars = c("SEX", "AGE", "AGEGR1", "RACE", "ETHNIC")) {
  checkmate::assert_string(label)
  checkmate::assert_string(dataname)
  checkmate::assert_string(arm_var)
  checkmate::assert_character(sum_vars, min.len = 1L)

  teal::module(
    label        = label,
    datanames    = dataname,
    transformators = list(collect_arrow_transformator()),
    server = function(id, data) {
      shiny::moduleServer(id, function(input, output, session) {
        sum_vars_r <- shiny::reactive({
          intersect(input$sum_vars, names(data()[[dataname]]))
        })

        output$table <- shiny::renderUI({
          shiny::req(data())
          df <- data()[[dataname]]

          shiny::validate(
            shiny::need(is.data.frame(df),
              sprintf("%s must be a data.frame after collection", dataname)),
            shiny::need(arm_var %in% names(df),
              sprintf("Column '%s' not found in %s", arm_var, dataname)),
            shiny::need(is.factor(df[[arm_var]]),
              sprintf("'%s' must be a factor", arm_var)),
            shiny::need(length(sum_vars_r()) > 0L,
              "No valid summary variables selected")
          )

          vars <- sum_vars_r()
          anl  <- tern::df_explicit_na(df, omit_columns = setdiff(names(df), vars))
          anl  <- dplyr::mutate(anl, !!arm_var := droplevels(.data[[arm_var]]))
          alt  <- dplyr::filter(df, .data[[arm_var]] %in% levels(anl[[arm_var]]))
          alt  <- dplyr::mutate(alt, !!arm_var := droplevels(.data[[arm_var]]))

          lyt <- rtables::basic_table(show_colcounts = TRUE) |>
            rtables::split_cols_by(arm_var,
              split_fun = rtables::drop_split_levels) |>
            rtables::add_overall_col("All Patients") |>
            tern::analyze_vars(vars = vars, show_labels = "visible",
              na_str = "<Missing>", denom = "N_col")

          tbl <- rtables::build_table(lyt, df = anl, alt_counts_df = alt)
          shiny::HTML(rtables::toString(tbl))
        })

        output$ui_sum_vars <- shiny::renderUI({
          shiny::req(data())
          cols <- intersect(sum_vars, names(data()[[dataname]]))
          shiny::checkboxGroupInput(
            session$ns("sum_vars"), "Variables",
            choices = cols, selected = cols, inline = FALSE
          )
        })
      })
    },
    ui = function(id) {
      ns <- shiny::NS(id)
      shiny::fluidRow(
        shiny::column(2, shiny::uiOutput(ns("ui_sum_vars"))),
        shiny::column(10, shiny::uiOutput(ns("table")))
      )
    }
  )
}
