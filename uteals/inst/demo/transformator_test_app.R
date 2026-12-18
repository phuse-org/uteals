## Minimal test app for collect_arrow_transformator
##
## Run from repo root:
##   source("inst/demo/transformator_test_app.R")

suppressPackageStartupMessages({
  library(shiny)
  library(teal)
  library(teal.data)
  library(arrow)
  library(dplyr)
})

pkgload::load_all(quiet = TRUE)

# ── Data ──────────────────────────────────────────────────────────────────────
tmp <- tempfile(fileext = ".parquet")
arrow::write_parquet(
  data.frame(
    USUBJID = sprintf("S-%03d", 1:100),
    ARM     = factor(rep(c("Placebo", "Active"), 50)),
    SEX     = sample(c("F", "M"), 100, replace = TRUE),
    AGE     = sample(60:85, 100, replace = TRUE),
    SAFFL   = sample(c("Y", "N"), 100, replace = TRUE, prob = c(0.8, 0.2))
  ),
  tmp
)

td <- teal_data() |>
  within(
    { library(arrow); ADSL <- arrow::open_dataset(p) },
    p = tmp
  )
teal.data::join_keys(td) <- teal.data::join_keys(
  teal.data::join_key("ADSL", "ADSL", "USUBJID")
)

# ── App ───────────────────────────────────────────────────────────────────────
teal::init(
  data = td,
  modules = teal::modules(
    teal::example_module(
      label          = "Arrow (with transformator)",
      transformators = list(collect_arrow_transformator())
    ),
    teal::example_module(
      label = "Arrow (no transformator)"
    )
  ),
  filter = teal_slices(
    teal_slice("ADSL", "SAFFL", selected = "Y"),
    teal_slice("ADSL", "SEX",   selected = NULL)
  )
) |> shiny::runApp(port = 39880L, launch.browser = FALSE)
