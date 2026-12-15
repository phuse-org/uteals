make_qenv <- function(code) {
  teal.code::eval_code(teal.code::qenv(), code)
}

table_code <- "table <- rtables::build_table(
  rtables::analyze(rtables::split_cols_by(rtables::basic_table(), 'Species'), 'Sepal.Length'),
  iris
)"
plot_code <- "plot <- ggplot2::ggplot(iris, ggplot2::aes(Sepal.Length, Sepal.Width)) + ggplot2::geom_point()"

# ---- gridify_decorate(): the non-Shiny core --------------------------------

testthat::test_that("gridify_decorate wraps an rtables table and records reproducible code", {
  q <- make_qenv(table_code)
  res <- gridify_decorate(
    q, "table",
    layout = quote(gridify::pharma_layout_A4()),
    texts = list(title_1 = "Table 1", note = "", footer_left = NULL),
    watermark = list(text = "DRAFT", rotation = 30, font_size = 60, colour = "red", opacity = 0.2)
  )

  testthat::expect_s4_class(res[["table"]], "gridifyClass")
  code <- teal.code::get_code(res)
  testthat::expect_match(code, "formatters::toString(table, hsep = \"-\")", fixed = TRUE)
  testthat::expect_match(code, "gridify::pharma_layout_A4()", fixed = TRUE)
  testthat::expect_match(code, "gridify::set_cell(table, \"title_1\", \"Table 1\")", fixed = TRUE)
  testthat::expect_match(code, "rot = 30", fixed = TRUE)
  testthat::expect_no_match(code, "\"note\"", fixed = TRUE) # empty text is skipped
  testthat::expect_no_match(code, "\"footer_left\"", fixed = TRUE) # NULL text is skipped
  testthat::expect_identical(res[["table"]]@elements$watermark$text, "DRAFT")
  testthat::expect_identical(res[["table"]]@elements$watermark$gpar$col, "red")
})

testthat::test_that("gridify_decorate code reproduces the decorated object", {
  q <- make_qenv(plot_code)
  res <- gridify_decorate(q, "plot", layout = quote(gridify::simple_layout()), texts = list(title = "My plot"))

  testthat::expect_s4_class(res[["plot"]], "gridifyClass")
  env <- new.env()
  eval(parse(text = teal.code::get_code(res)), envir = env)
  testthat::expect_s4_class(env$plot, "gridifyClass")
  testthat::expect_identical(env$plot@elements$title$text, "My plot")
})

testthat::test_that("gridify_decorate repeats the watermark text in spaced lines", {
  q <- make_qenv(table_code)
  wm <- utils::modifyList(gridify_watermark_defaults(), list(text = "DRAFT", repeats = 3L))
  res <- gridify_decorate(q, "table", layout = quote(gridify::pharma_layout_A4()), watermark = wm)

  code <- teal.code::get_code(res)
  testthat::expect_match(code, "paste(rep(\"DRAFT\", 3L), collapse = \"\\n\")", fixed = TRUE)
  testthat::expect_match(code, "lineheight = 2.5", fixed = TRUE)
  testthat::expect_identical(res[["table"]]@elements$watermark$text, "DRAFT\nDRAFT\nDRAFT")

  single <- gridify_decorate(
    q, "table",
    layout = quote(gridify::pharma_layout_A4()),
    watermark = utils::modifyList(wm, list(repeats = 1L))
  )
  testthat::expect_no_match(teal.code::get_code(single), "lineheight", fixed = TRUE)
  testthat::expect_identical(single[["table"]]@elements$watermark$text, "DRAFT")
})

testthat::test_that("gridify_decorate skips the watermark when its text is empty", {
  q <- make_qenv(table_code)
  res <- gridify_decorate(
    q, "table",
    layout = quote(gridify::pharma_layout_A4()),
    watermark = utils::modifyList(gridify_watermark_defaults(), list(text = ""))
  )
  testthat::expect_null(res[["table"]]@elements$watermark)
})

testthat::test_that("gridify_decorate warns and leaves an already gridified object unchanged", {
  q <- make_qenv(table_code)
  once <- gridify_decorate(q, "table", layout = quote(gridify::simple_layout()))
  testthat::expect_warning(
    twice <- gridify_decorate(once, "table", layout = quote(gridify::simple_layout())),
    "`table` is already a gridify object, so the selected layout, cells and watermark are not applied.",
    fixed = TRUE
  )
  testthat::expect_identical(teal.code::get_code(once), teal.code::get_code(twice))
})

testthat::test_that("gridify_object_expr errors for unsupported classes", {
  testthat::expect_error(
    gridify_object_expr(data.frame(a = 1), as.name("table")),
    "gridify_decorator does not support objects of class 'data.frame'.",
    fixed = TRUE
  )
})

# ---- argument checks --------------------------------------------------------

testthat::test_that("gridify_layout_cells lists cells and rejects non-layouts", {
  testthat::expect_true("watermark" %in% gridify_layout_cells(quote(gridify::pharma_layout_A4())))
  testthat::expect_false("watermark" %in% gridify_layout_cells(quote(gridify::simple_layout())))
  testthat::expect_error(
    gridify_layout_cells(quote(list())),
    "Each element of `layouts` must be a call returning a gridify::gridifyLayout object.",
    fixed = TRUE
  )
})

testthat::test_that("gridify_watermark_problem returns a message for each invalid setting", {
  ok <- gridify_watermark_defaults()
  testthat::expect_null(gridify_watermark_problem(ok))
  testthat::expect_identical(
    gridify_watermark_problem(utils::modifyList(ok, list(text = 1))),
    "Watermark text must be a single string."
  )
  testthat::expect_identical(
    gridify_watermark_problem(utils::modifyList(ok, list(rotation = NA_real_))),
    "Watermark rotation must be a number."
  )
  testthat::expect_identical(
    gridify_watermark_problem(utils::modifyList(ok, list(font_size = 0))),
    "Watermark font size must be a number of 1 or more."
  )
  testthat::expect_identical(
    gridify_watermark_problem(utils::modifyList(ok, list(colour = "nope"))),
    "Watermark colour must be a hex code or an R colour name."
  )
  testthat::expect_identical(
    gridify_watermark_problem(utils::modifyList(ok, list(opacity = 2))),
    "Watermark opacity must be a number between 0 and 1."
  )
  testthat::expect_identical(
    gridify_watermark_problem(utils::modifyList(ok, list(repeats = 1.5))),
    "Watermark repeats must be a whole number of 1 or more."
  )
  # numericInput() returns doubles, so 2 (not just 2L) must be accepted
  testthat::expect_null(gridify_watermark_problem(utils::modifyList(ok, list(repeats = 2))))
})

testthat::test_that("gridify_decorator validates its arguments", {
  testthat::skip_if_not_installed("teal")
  testthat::expect_s3_class(gridify_decorator("table"), "teal_transform_module")
  testthat::expect_error(
    gridify_decorator(1),
    "Assertion on 'output_name' failed: Must be of type 'string', not 'double'.",
    fixed = TRUE
  )
  testthat::expect_error(
    gridify_decorator("table", layouts = list()),
    "Assertion on 'layouts' failed: Must have length >= 1, but has length 0.",
    fixed = TRUE
  )
  testthat::expect_error(
    gridify_decorator("table", layouts = list(gridify::simple_layout())),
    "Assertion on 'layouts' failed: Must have names.",
    fixed = TRUE
  )
  testthat::expect_error(
    gridify_decorator("table", layouts = list(Simple = gridify::simple_layout())),
    paste0(
      "Assertion on 'layouts' failed: May only contain the following types: {call}, ",
      "but element 1 has type 'gridifyLayout'."
    ),
    fixed = TRUE
  )
  testthat::expect_error(
    gridify_decorator("table", cells = list(title = 1)),
    paste0(
      "Assertion on 'cells' failed: May only contain the following types: {character}, ",
      "but element 1 has type 'numeric'."
    ),
    fixed = TRUE
  )
  testthat::expect_error(
    gridify_decorator("table", cells = list(title = c("A", "B"))),
    "Each element of `cells` must be a single string.",
    fixed = TRUE
  )
  testthat::expect_error(
    gridify_decorator("table", watermark = list(colour = "not-a-colour")),
    "Watermark colour must be a hex code or an R colour name.",
    fixed = TRUE
  )
  testthat::expect_error(
    gridify_decorator("table", watermark = list(opacity = 2)),
    "Watermark opacity must be a number between 0 and 1.",
    fixed = TRUE
  )
  testthat::expect_error(
    gridify_decorator("table", watermark = list(size = 10)),
    paste0(
      "Assertion on 'names(watermark)' failed: Must be a subset of ",
      "{'text','rotation','font_size','colour','opacity','repeats'}, but has additional elements {'size'}."
    ),
    fixed = TRUE
  )
  testthat::expect_error(
    gridify_decorator("table", watermark = list(repeats = 0)),
    "Watermark repeats must be a whole number of 1 or more.",
    fixed = TRUE
  )
  testthat::expect_error(
    gridify_decorator("table", watermark = list(repeats = 1.5)),
    "Watermark repeats must be a whole number of 1 or more.",
    fixed = TRUE
  )
})

# ---- Shiny server -----------------------------------------------------------

testthat::test_that("gridify_decorator server applies the selected layout, cells and watermark", {
  testthat::skip_if_not_installed("teal")
  decorator <- gridify_decorator(
    "table",
    cells = list(title_1 = "Initial title"),
    watermark = list(text = "DRAFT")
  )
  mock_data <- shiny::reactive(make_qenv(table_code))

  shiny::testServer(decorator$server, args = list(data = mock_data), {
    session$setInputs(layout = "Pharma (A4)")
    res <- session$getReturned()()
    testthat::expect_s4_class(res[["table"]], "gridifyClass")
    testthat::expect_identical(res[["table"]]@elements$title_1$text, "Initial title")
    testthat::expect_identical(res[["table"]]@elements$watermark$text, "DRAFT")

    session$setInputs(cell_title_1 = "Edited title", wm_text = "FINAL", wm_colour = "blue", wm_repeats = 2)
    res <- session$getReturned()()
    testthat::expect_identical(res[["table"]]@elements$title_1$text, "Edited title")
    testthat::expect_identical(res[["table"]]@elements$watermark$gpar$col, "blue")
    testthat::expect_identical(res[["table"]]@elements$watermark$text, "FINAL\nFINAL")

    session$setInputs(layout = "Simple", cell_title = "Simple title")
    res <- session$getReturned()()
    testthat::expect_identical(res[["table"]]@elements$title$text, "Simple title")
    testthat::expect_null(res[["table"]]@elements$watermark)
  })
})

testthat::test_that("gridify_decorator server rejects an invalid watermark colour", {
  testthat::skip_if_not_installed("teal")
  decorator <- gridify_decorator("table", watermark = list(text = "DRAFT"))
  mock_data <- shiny::reactive(make_qenv(table_code))

  shiny::testServer(decorator$server, args = list(data = mock_data), {
    session$setInputs(layout = "Pharma (A4)", wm_colour = "not-a-colour")
    testthat::expect_error(
      session$getReturned()(),
      "Watermark colour must be a hex code or an R colour name.",
      fixed = TRUE
    )
  })
})

# ---- teal.widgets methods ---------------------------------------------------

testthat::test_that("render_table_to_html.gridifyClass returns an inline PNG image", {
  obj <- gridify_decorate(
    make_qenv(table_code), "table",
    layout = quote(gridify::pharma_layout_A4()), texts = list(title_1 = "Table 1")
  )[["table"]]
  html <- render_table_to_html.gridifyClass(obj, width = 4, height = 3, res = 30)
  testthat::expect_s3_class(html, "shiny.tag")
  testthat::expect_identical(html$name, "img")
  testthat::expect_match(html$attribs$src, "^data:image/png;base64,")

  testthat::skip_if_not_installed("png")
  img <- png::readPNG(jsonlite::base64_dec(sub("^data:image/png;base64,", "", html$attribs$src)))
  testthat::expect_gt(length(unique(as.vector(img))), 1) # not a blank image
})

testthat::test_that("export_table.gridifyClass writes a PDF and rejects other formats", {
  obj <- gridify_decorate(make_qenv(table_code), "table", layout = quote(gridify::simple_layout()))[["table"]]
  file <- withr::local_tempfile(fileext = ".pdf")
  testthat::expect_silent(export_table.gridifyClass(obj, file = file, format = ".pdf"))
  testthat::expect_true(file.exists(file))
  # teal.widgets passes file_name; it must be consumed rather than sent to the PDF device
  testthat::expect_silent(export_table.gridifyClass(obj, file = file, format = ".pdf", file_name = "t.pdf"))
  testthat::expect_identical(readBin(file, "raw", 4), charToRaw("%PDF"))

  testthat::expect_error(
    export_table.gridifyClass(obj, file = file, format = ".csv"),
    "Only PDF download is supported for tables decorated with gridify_decorator().",
    fixed = TRUE
  )
})
