# Methods that let `teal.widgets::table_with_settings` show and download
# `gridifyClass` objects created by `gridify_decorator()`.
#
# NOTE: `render_table_to_html()` and `export_table()` are internal generics of
# `teal.widgets`. The methods are registered lazily (only when `teal.widgets`
# is loaded) via `@exportS3Method`. If `teal.widgets` renames or removes these
# generics, the methods simply stop being used, and gridified tables fall back
# to teal.widgets' "Unsupported table type" error.

#' Render a `gridifyClass` object as an HTML image
#'
#' Used by `teal.widgets::table_with_settings` to display tables decorated with
#' [gridify_decorator()].
#'
#' @param x (`gridifyClass`) object to render.
#' @param width,height (`numeric(1)`) image size in inches. Defaults to A4 landscape,
#'   matching [gridify::export_to()].
#' @param res (`numeric(1)`) resolution in pixels per inch.
#' @param ... not used.
#' @return `shiny.tag` `<img>` with the PNG inlined as a data URI.
#' @keywords internal
#' @exportS3Method teal.widgets::render_table_to_html
# nolint start: object_name_linter, object_length_linter. S3 method names are fixed by generic and class.
render_table_to_html.gridifyClass <- function(x, width = 11.69, height = 8.27, res = 96, ...) {
  file <- tempfile(fileext = ".png")
  on.exit(unlink(file), add = TRUE)
  # export_to() draws with gridify's own print method and closes the device
  gridify::export_to(x, to = file, width = width, height = height, units = "in", res = res)
  src <- paste0("data:image/png;base64,", jsonlite::base64_enc(readBin(file, "raw", file.info(file)$size)))
  tags$img(src = src, alt = "Gridified table", style = "max-width: 100%; height: auto;")
}

#' Export a `gridifyClass` object from `teal.widgets::table_with_settings`
#'
#' Only PDF is supported, because a gridified table is a drawing rather than
#' tabular data.
#'
#' @param x (`gridifyClass`) object to export.
#' @param file (`character(1)`) path to write to.
#' @param format (`character(1)`) file extension chosen by the user, e.g. `".pdf"`.
#' @param paginate,lpp,file_name not used. `file_name` is sent by `teal.widgets::table_with_settings`
#'   and must not reach [gridify::export_to()], which would forward it to the graphics device.
#' @param ... passed to [gridify::export_to()].
#' @return `NULL`, invisibly. Called for its side effect.
#' @keywords internal
#' @exportS3Method teal.widgets::export_table
export_table.gridifyClass <- function(x, file, format, paginate = FALSE, lpp = NULL, file_name = file, ...) {
  if (!identical(format, ".pdf")) {
    stop("Only PDF download is supported for tables decorated with gridify_decorator().", call. = FALSE)
  }
  # export_to() picks the device from the file extension
  pdf_file <- if (grepl("\\.pdf$", file, ignore.case = TRUE)) file else paste0(file, ".pdf")
  gridify::export_to(x, to = pdf_file, ...)
  if (!identical(pdf_file, file)) file.rename(pdf_file, file)
  invisible(NULL)
}
# nolint end
