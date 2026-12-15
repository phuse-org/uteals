#' Gridify Decorator
#'
#' @description `r lifecycle::badge("experimental")`
#' Creates a `teal_transform_module` that places a plot or table output into a
#' [`gridify`][gridify::gridify] layout. The user picks a layout and fills in
#' its text cells (titles, headers, footers, notes, ...) and, for layouts that
#' have one, a watermark.
#'
#' @param output_name (`character(1)`) name of the output object to decorate (e.g. `"plot"` or `"table"`).
#' @param layouts (named `list` of `call`) layouts the user can choose from. Each element is an
#'   unevaluated call returning a [gridify::gridifyLayout()], e.g. `quote(gridify::pharma_layout_A4())`.
#'   Calls are inserted into the reproducible code as they are, so custom layouts should use
#'   namespaced functions (`pkg::my_layout()`) or a full `gridify::gridifyLayout(...)` call.
#'   The first element is selected by default.
#' @param cells (named `list` of `character(1)`) initial text for the layout cells, e.g.
#'   `list(title_1 = "Table 14.1.1", footer_left = "Program: t_dm.R")`. Cells not listed start empty,
#'   in which case the layout's own default text (if any) is kept.
#' @param watermark (named `list`) initial watermark settings, used only by layouts that have a
#'   `watermark` cell. Elements: `text` (`character(1)`, empty for no watermark),
#'   `rotation` (`numeric(1)`, degrees), `font_size` (`numeric(1)`), `colour` (`character(1)`,
#'   hex code or R colour name), `opacity` (`numeric(1)` between 0 and 1) and `repeats`
#'   (`integer(1)`, number of times the text is repeated, stacked in lines and rotated together;
#'   reduce `font_size` for higher values so the text stays on the page).
#'
#' @return [`teal::teal_transform_module()`]
#'
#' @details
#' Supported output objects:
#' * `ggplot` (including `patchwork`), `grob`, `gt_tbl` and `flextable` objects are passed to gridify directly;
#' * `trellis` and `recordedplot` objects are converted with [ggplotify::as.grob()];
#' * `rtables` tables (`VTableTree`) and `rlistings` listings (`listing_df`) are rendered as monospaced
#'   text with [formatters::toString()] (with `-` as header separator), so no extra dependency is needed.
#'
#' If the output object is already a `gridifyClass` object, it is returned unchanged with a warning.
#'
#' The decorated object is a `gridifyClass` object. Plots are drawn through its `print()` method.
#' Tables are shown in `teal.widgets::table_with_settings` as an image: `uteals` registers methods
#' for the internal `teal.widgets` generics `render_table_to_html()` and `export_table()` (PDF only).
#'
#' @examples
#' gridify_decorator(
#'   "table",
#'   cells = list(title_1 = "Table 1: Demographics"),
#'   watermark = list(text = "DRAFT")
#' )
#'
#' library(teal.modules.general)
#'
#' plot_module <- tm_g_scatterplot(
#'   label = "Scatter Plot",
#'   x = data_extract_spec(
#'     dataname = "IRIS",
#'     select = select_spec(
#'       choices = variable_choices("IRIS", c("Sepal.Length", "Sepal.Width")),
#'       selected = "Sepal.Length"
#'     )
#'   ),
#'   y = data_extract_spec(
#'     dataname = "IRIS",
#'     select = select_spec(
#'       choices = variable_choices("IRIS", c("Petal.Length", "Petal.Width")),
#'       selected = "Petal.Length"
#'     )
#'   ),
#'   decorators = list(
#'     plot = gridify_decorator(
#'       "plot",
#'       cells = list(title_1 = "Figure 1", footer_left = "Source: iris"),
#'       watermark = list(text = "DRAFT", colour = "red", opacity = 0.2)
#'     )
#'   )
#' )
#'
#' app <- init(
#'   data = teal_data(IRIS = iris),
#'   modules = list(plot_module)
#' )
#'
#' if (interactive()) {
#'   shinyApp(app$ui, app$server)
#' }
#'
#' @export
gridify_decorator <- function(output_name,
                              layouts = list(
                                "Pharma (A4)" = quote(gridify::pharma_layout_A4()),
                                "Pharma (Letter)" = quote(gridify::pharma_layout_letter()),
                                "Simple" = quote(gridify::simple_layout()),
                                "Complex" = quote(gridify::complex_layout())
                              ),
                              cells = list(),
                              watermark = list()) {
  checkmate::assert_string(output_name)
  checkmate::assert_list(layouts, types = "call", min.len = 1, names = "unique")
  checkmate::assert_list(cells, types = "character", names = "unique")
  if (!all(lengths(cells) == 1L)) {
    stop("Each element of `cells` must be a single string.", call. = FALSE)
  }
  checkmate::assert_list(watermark, names = "unique")
  checkmate::assert_subset(names(watermark), c("text", "rotation", "font_size", "colour", "opacity", "repeats"))
  watermark <- utils::modifyList(gridify_watermark_defaults(), watermark)
  watermark_problem <- gridify_watermark_problem(watermark)
  if (!is.null(watermark_problem)) {
    stop(watermark_problem, call. = FALSE)
  }

  layout_cells <- lapply(layouts, gridify_layout_cells)

  teal::teal_transform_module(
    label = "Gridify decorator",
    ui = function(id) {
      ns <- NS(id)
      tagList(
        selectInput(ns("layout"), label = "Layout", choices = names(layouts), selected = names(layouts)[1]),
        uiOutput(ns("cells_ui"))
      )
    },
    server = function(id, data) {
      moduleServer(id, function(input, output, session) {
        ns <- session$ns

        output$cells_ui <- renderUI({
          req(input$layout)
          cell_names <- layout_cells[[input$layout]]
          # isolate() keeps what the user typed when they switch layouts
          current <- function(input_id, default) {
            value <- shiny::isolate(input[[input_id]])
            if (is.null(value)) default else value
          }
          text_inputs <- lapply(setdiff(cell_names, "watermark"), function(cell) {
            textInput(
              ns(paste0("cell_", cell)),
              label = cell,
              value = current(paste0("cell_", cell), if (is.null(cells[[cell]])) "" else cells[[cell]]),
              updateOn = "blur"
            )
          })
          watermark_inputs <- if ("watermark" %in% cell_names) {
            tags$fieldset(
              tags$legend("Watermark", style = "font-size: 1em;"),
              textInput(
                ns("wm_text"), "Text",
                value = current("wm_text", watermark$text), updateOn = "blur"
              ),
              shiny::numericInput(ns("wm_rotation"), "Rotation (degrees)", value = current("wm_rotation", watermark$rotation)),
              shiny::numericInput(
                ns("wm_font_size"), "Font size",
                value = current("wm_font_size", watermark$font_size), min = 1
              ),
              textInput(
                ns("wm_colour"), "Colour (hex or R colour name)",
                value = current("wm_colour", watermark$colour), updateOn = "blur"
              ),
              shiny::sliderInput(
                ns("wm_opacity"), "Opacity",
                min = 0, max = 1, step = 0.05, value = current("wm_opacity", watermark$opacity)
              ),
              shiny::numericInput(
                ns("wm_repeats"), "Repeats",
                value = current("wm_repeats", watermark$repeats), min = 1, step = 1
              )
            )
          }
          tagList(text_inputs, watermark_inputs)
        })

        reactive({
          req(data(), input$layout)
          value_or <- function(input_id, default) {
            value <- input[[input_id]]
            if (is.null(value)) default else value
          }
          cell_names <- layout_cells[[input$layout]]
          text_cells <- setdiff(cell_names, "watermark")
          texts <- lapply(text_cells, function(cell) value_or(paste0("cell_", cell), cells[[cell]]))
          names(texts) <- text_cells
          wm <- NULL
          if ("watermark" %in% cell_names) {
            wm <- lapply(names(watermark), function(field) value_or(paste0("wm_", field), watermark[[field]]))
            names(wm) <- names(watermark)
            shiny::validate(shiny::need(is.null(gridify_watermark_problem(wm)), gridify_watermark_problem(wm)))
          }
          gridify_decorate(
            data = data(),
            output_name = output_name,
            layout = layouts[[input$layout]],
            texts = texts,
            watermark = wm
          )
        })
      })
    }
  )
}

#' Default watermark settings for `gridify_decorator()`
#' @return named `list`.
#' @keywords internal
#' @noRd
gridify_watermark_defaults <- function() {
  list(text = "", rotation = 45, font_size = 80, colour = "#000000", opacity = 0.3, repeats = 1L)
}

#' Check watermark settings
#' @param watermark (named `list`) watermark settings, see [gridify_decorator()].
#' @return `NULL` if valid, otherwise a `character(1)` message for the user.
#' @keywords internal
#' @noRd
gridify_watermark_problem <- function(watermark) {
  if (!checkmate::test_string(watermark$text)) {
    "Watermark text must be a single string."
  } else if (!checkmate::test_number(watermark$rotation)) {
    "Watermark rotation must be a number."
  } else if (!checkmate::test_number(watermark$font_size, lower = 1)) {
    "Watermark font size must be a number of 1 or more."
  } else if (!gridify_is_colour(watermark$colour)) {
    "Watermark colour must be a hex code or an R colour name."
  } else if (!checkmate::test_number(watermark$opacity, lower = 0, upper = 1)) {
    "Watermark opacity must be a number between 0 and 1."
  } else if (!checkmate::test_int(watermark$repeats, lower = 1)) {
    "Watermark repeats must be a whole number of 1 or more."
  }
}

#' Is a string a valid colour?
#' @param x object to check.
#' @return `logical(1)`.
#' @keywords internal
#' @noRd
gridify_is_colour <- function(x) {
  checkmate::test_string(x, min.chars = 1) &&
    !inherits(try(grDevices::col2rgb(x), silent = TRUE), "try-error")
}

#' Get the cell names of a layout call
#' @param layout (`call`) unevaluated call returning a `gridifyLayout`.
#' @return `character` vector of cell names.
#' @keywords internal
#' @noRd
gridify_layout_cells <- function(layout) {
  layout_obj <- eval(layout, envir = new.env(parent = globalenv()))
  if (!inherits(layout_obj, "gridifyLayout")) {
    stop("Each element of `layouts` must be a call returning a gridify::gridifyLayout object.", call. = FALSE)
  }
  names(layout_obj@cells@cells)
}

#' Build the call that turns an output object into something `gridify::gridify()` accepts
#' @param x the output object.
#' @param output_sym (`name`) symbol of the output object in the `teal_data`.
#' @return a `call` or `name`, or `NULL` if `x` is already a `gridifyClass` object.
#' @keywords internal
#' @noRd
gridify_object_expr <- function(x, output_sym) {
  if (inherits(x, "gridifyClass")) {
    NULL
  } else if (inherits(x, "patchwork")) {
    bquote(patchwork::patchworkGrob(.(output_sym)))
  } else if (inherits(x, c("ggplot", "grob", "gt_tbl", "flextable"))) {
    output_sym
  } else if (inherits(x, c("trellis", "recordedplot"))) {
    bquote(ggplotify::as.grob(.(output_sym)))
  } else if (inherits(x, c("VTableTree", "listing_df"))) {
    bquote(
      grid::textGrob(
        # ASCII separator: the default em dash cannot be encoded by the standard pdf() device
        formatters::toString(.(output_sym), hsep = "-"),
        gp = grid::gpar(fontfamily = "mono")
      )
    )
  } else {
    stop(
      sprintf(
        "gridify_decorator does not support objects of class '%s'.",
        paste(class(x), collapse = "', '")
      ),
      call. = FALSE
    )
  }
}

#' Apply a gridify layout to an object in a `teal_data`
#'
#' Pure (non-Shiny) part of [gridify_decorator()], kept separate so it can be unit tested.
#'
#' @param data (`teal_data`) data containing the output object.
#' @param output_name (`character(1)`) name of the output object.
#' @param layout (`call`) unevaluated call returning a `gridifyLayout`.
#' @param texts (named `list` of `character(1)`) text per cell; `NULL` or empty strings are skipped.
#' @param watermark (named `list` or `NULL`) watermark settings, see [gridify_decorator()].
#' @return `teal_data` with the output object replaced by a `gridifyClass` object.
#' @keywords internal
#' @noRd
gridify_decorate <- function(data, output_name, layout, texts = list(), watermark = NULL) {
  output_sym <- as.name(output_name)
  object_expr <- gridify_object_expr(data[[output_name]], output_sym)
  if (is.null(object_expr)) {
    warning(
      sprintf(
        "`%s` is already a gridify object, so the selected layout, cells and watermark are not applied.",
        output_name
      ),
      call. = FALSE
    )
    return(data)
  }

  calls <- list(
    bquote(
      .(output_sym) <- gridify::gridify(object = .(object_expr), layout = .(layout))
    )
  )

  for (cell in names(texts)) {
    text <- texts[[cell]]
    if (!is.null(text) && nzchar(text)) {
      calls <- c(calls, bquote(
        .(output_sym) <- gridify::set_cell(.(output_sym), .(cell), .(text))
      ))
    }
  }

  if (!is.null(watermark) && nzchar(watermark$text)) {
    repeats <- if (is.null(watermark$repeats)) 1L else as.integer(watermark$repeats)
    text <- watermark$text
    gpar_args <- list(
      fontsize = as.numeric(watermark$font_size),
      col = watermark$colour,
      alpha = as.numeric(watermark$opacity)
    )
    # gridify's watermark cell holds one text, so repeats are spaced lines rotated together
    if (repeats > 1L) {
      text <- bquote(paste(rep(.(text), .(repeats)), collapse = "\n"))
      gpar_args$lineheight <- 2.5
    }
    gpar <- as.call(c(list(quote(grid::gpar)), gpar_args))
    calls <- c(calls, bquote(
      .(output_sym) <- gridify::set_cell(
        .(output_sym), "watermark", .(text),
        rot = .(as.numeric(watermark$rotation)), gpar = .(gpar)
      )
    ))
  }

  teal.code::eval_code(data, as.expression(calls))
}
