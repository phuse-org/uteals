## uteals Arrow Pushdown Demo
##
## Run from the repo root:
##   source("inst/demo/arrow_demo_app.R")

suppressPackageStartupMessages({
  library(shiny)
  library(teal)
  library(teal.data)
  library(teal.transform)
  library(teal.modules.clinical)
  library(arrow)
  library(dplyr)
  library(pharmaverseadam)
})

pkgload::load_all(quiet = TRUE)

.demo_dir <- local({
  for (i in seq_len(sys.nframe())) {
    f <- sys.frame(i)$ofile
    if (!is.null(f) && nzchar(f)) return(dirname(normalizePath(f, mustWork = FALSE)))
  }
  getwd()
})
source(file.path(.demo_dir, "simulate_adam.R"))

# ── 1. Simulate & write Parquet ───────────────────────────────────────────────

N_SUBJECTS <- 50000L
message(sprintf("Simulating %d subjects...", N_SUBJECTS))
ds <- simulate_adam(n_subjects = N_SUBJECTS)

parquet_dir <- file.path(tempdir(), "uteals_demo")
dir.create(parquet_dir, showWarnings = FALSE)
adsl_path <- file.path(parquet_dir, "ADSL.parquet")
adae_path <- file.path(parquet_dir, "ADAE.parquet")

arrow::write_parquet(ds$ADSL, adsl_path)
arrow::write_parquet(ds$ADAE, adae_path)

full_mb   <- list(ADSL = round(as.numeric(object.size(ds$ADSL)) / 1e6, 1),
                  ADAE = round(as.numeric(object.size(ds$ADAE)) / 1e6, 1))
full_rows <- list(ADSL = nrow(ds$ADSL), ADAE = nrow(ds$ADAE))
full_cols <- list(ADSL = ncol(ds$ADSL), ADAE = ncol(ds$ADAE))

rm(ds); gc(verbose = FALSE)

# ── 2. teal_data via within() ─────────────────────────────────────────────────

td <- teal_data() |>
  within(
    {
      library(arrow)
      library(dplyr)
      ADSL <- arrow::open_dataset(adsl_path)
      ADAE <- arrow::open_dataset(adae_path)
    },
    adsl_path = adsl_path,
    adae_path = adae_path
  )

teal.data::join_keys(td) <- teal.data::join_keys(
  teal.data::join_key("ADSL", "ADSL", c("STUDYID", "USUBJID")),
  teal.data::join_key("ADAE", "ADAE", c("STUDYID", "USUBJID", "AESEQ")),
  teal.data::join_key("ADSL", "ADAE", c("STUDYID", "USUBJID"))
)

# ── 3. Modules ────────────────────────────────────────────────────────────────
# Column pruning: only these columns are collected from Parquet per dataset.
# Key columns (STUDYID, USUBJID, AESEQ) are always retained automatically.
register_arrow_select_columns("ADSL", c(
  "STUDYID", "USUBJID", "ARM", "ACTARM", "TRT01P", "TRT01A",
  "SEX", "AGE", "AGEU", "AGEGR1", "RACE", "RACEGR1", "ETHNIC", "SAFFL",
  "EOSSTT", "TRTDURD", "DTHFL", "WEIGHTBL", "HEIGHTBL", "BMIBL"
))
register_arrow_select_columns("ADAE", c(
  "STUDYID", "USUBJID", "AESEQ", "ARM", "ACTARM",
  "AEBODSYS", "AESOC", "AEDECOD", "AETERM",
  "AESEV", "AESER", "AEREL", "SAFFL", "TRTEMFL"
))

arm_var <- teal.transform::choices_selected(c("ARM", "ACTARM"), "ARM")

mod_ae <- teal.modules.clinical::tm_t_events(
  label      = "Adverse Events",
  dataname   = "ADAE",
  arm_var    = arm_var,
  hlt        = choices_selected(c("AEBODSYS", "AESOC"), "AEBODSYS"),
  llt        = choices_selected(c("AEDECOD", "AETERM"), "AEDECOD"),
  add_total  = TRUE,
  prune_freq = 0.05,
  prune_diff = 0.02
)

mod_ae_grade <- teal.modules.clinical::tm_t_events_by_grade(
  label          = "AE by Severity",
  dataname       = "ADAE",
  arm_var        = arm_var,
  hlt            = choices_selected(c("AEBODSYS", "AESOC"), "AEBODSYS"),
  llt            = choices_selected(c("AEDECOD", "AETERM"), "AEDECOD"),
  grade          = choices_selected("AESEV", "AESEV"),
  grading_groups = list(
    "Any"        = c("MILD", "MODERATE", "SEVERE"),
    "Mod/Severe" = c("MODERATE", "SEVERE"),
    "Severe"     = "SEVERE"
  )
)

# ── 4. Banner helper ──────────────────────────────────────────────────────────

.pushdown_grid <- function(full_mb, full_rows, full_cols, pd) {
  cell <- function(text, style = "") tags$span(style = style, text)

  pd_cell <- function(nm) {
    p <- pd[[nm]]
    if (is.null(p))
      cell("pending first render\u2026", "color:#888; font-style:italic;")
    else
      cell(sprintf("%.1f MB (%d rows)", p$mb, p$rows), "color:#1a7f37;")
  }

  saved_cell <- function(nm, fmb) {
    p <- pd[[nm]]
    if (is.null(p))
      cell("\u2014", "color:#888;")
    else {
      pct <- round(100 * (fmb - p$mb) / fmb)
      cell(sprintf("%.1f MB (%d%%)", fmb - p$mb, pct), "color:#1a7f37; font-weight:bold;")
    }
  }

  total_full <- full_mb$ADSL + full_mb$ADAE
  if (!is.null(pd$ADSL) && !is.null(pd$ADAE)) {
    total_pd  <- pd$ADSL$mb + pd$ADAE$mb
    total_pct <- round(100 * (total_full - total_pd) / total_full)
    total_pd_cell <- cell(sprintf("%.1f MB", total_pd),
      "color:#1a7f37; font-weight:bold;")
    total_saved <- cell(sprintf("%.1f MB (%d%% reduction)", total_full - total_pd, total_pct),
      "color:#1a7f37; font-weight:bold;")
  } else {
    total_pd_cell <- cell("pending\u2026", "color:#888; font-style:italic;")
    total_saved   <- cell("\u2014", "color:#888;")
  }

  tags$div(
    style = paste(
      "display:grid; grid-template-columns:repeat(4,auto); gap:2px 24px;",
      "font-size:12px; background:#f0f4f8; padding:6px 12px;",
      "border-left:3px solid #0073bb; width:fit-content;"
    ),
    # header
    cell("Dataset",                        "font-weight:bold; color:#555;"),
    cell("\u274c Standard teal (full collect)", "font-weight:bold; color:#d9534f;"),
    cell("\u2714 uteals Arrow pushdown",    "font-weight:bold; color:#1a7f37;"),
    cell("RAM saved",                       "font-weight:bold; color:#555;"),
    # ADSL
    cell("ADSL"),
    cell(sprintf("%.1f MB (%d rows \u00d7 %d cols)", full_mb$ADSL, full_rows$ADSL, full_cols$ADSL),
      "color:#d9534f;"),
    pd_cell("ADSL"),
    saved_cell("ADSL", full_mb$ADSL),
    # ADAE
    cell("ADAE"),
    cell(sprintf("%.1f MB (%d rows \u00d7 %d cols)", full_mb$ADAE, full_rows$ADAE, full_cols$ADAE),
      "color:#d9534f;"),
    pd_cell("ADAE"),
    saved_cell("ADAE", full_mb$ADAE),
    # total
    cell("Total", "font-weight:bold;"),
    cell(sprintf("%.1f MB", total_full), "color:#d9534f; font-weight:bold;"),
    total_pd_cell,
    total_saved
  )
}

# ── 5. App ────────────────────────────────────────────────────────────────────

# Patch .append_evaluated_code to surface the real qenv.error
local({
  orig_make   <- getFromNamespace(".make_filtered_teal_data", "teal")
  orig_append <- getFromNamespace(".append_evaluated_code", "teal")
  orig_modified <- getFromNamespace(".append_modified_data", "teal")

  # Fix: .append_modified_data creates an unlocked env which causes
  # validObject(teal_data) to fail with "@.xData must be locked".
  # Lock the env after coalescing.
  patched_modified <- function(data, objects) {
    result <- orig_modified(data, objects)
    env <- as.environment(result)
    if (!environmentIsLocked(env)) {
      lockEnvironment(env)
      message("[uteals] .append_modified_data: locked env, datasets: ", paste(names(objects), collapse=", "))
    }
    result
  }
  assignInNamespace(".append_modified_data", patched_modified, ns = "teal")

  patched_append <- function(data, code, filter_states) {
    result <- orig_append(data, code, filter_states)
    if (inherits(result, "qenv.error")) {
      cond <- attr(result, "condition")
      message("[uteals] .append_evaluated_code qenv.error: ",
        if (!is.null(cond)) conditionMessage(cond) else "unknown")
      message("[uteals] code was:\n", paste(code, collapse="\n"))
    }
    result
  }
  assignInNamespace(".append_evaluated_code", patched_append, ns = "teal")

  patched_make <- function(modules, data, datasets, datanames) {
    message("[uteals] .make_filtered_teal_data called, datanames: ", paste(datanames, collapse=", "))
    result <- orig_make(modules, data, datasets, datanames)
    if (inherits(result, "qenv.error")) {
      cond <- attr(result, "condition")
      message("[uteals] .make_filtered_teal_data qenv.error for [",
        paste(datanames, collapse=","), "]: ",
        if (!is.null(cond)) conditionMessage(cond) else "unknown")
    } else {
      message("[uteals] .make_filtered_teal_data OK for [", paste(datanames, collapse=","),
        "], env locked: ", environmentIsLocked(as.environment(result)))
    }
    result
  }
  assignInNamespace(".make_filtered_teal_data", patched_make, ns = "teal")
})

teal_app <- teal::init(
  data    = td,
  title   = "uteals \u2014 Arrow Pushdown Demo",
  modules = teal::modules(mod_ae, mod_ae_grade),
  filter  = teal_slices(
    teal_slice("ADSL", "SAFFL",   selected = "Y",  title = "Safety Population"),
    teal_slice("ADSL", "SEX",     selected = NULL, title = "Sex"),
    teal_slice("ADSL", "AGEGR1",  selected = NULL, title = "Age Group"),
    teal_slice("ADSL", "RACE",    selected = NULL, title = "Race"),
    teal_slice("ADAE", "SAFFL",   selected = "Y",  title = "Safety Population"),
    teal_slice("ADAE", "TRTEMFL", selected = "Y",  title = "Treatment-Emergent"),
    teal_slice("ADAE", "AESER",   selected = NULL, title = "Serious AEs"),
    teal_slice("ADAE", "AESEV",   selected = NULL, title = "AE Severity"),
    teal_slice("ADAE", "AEREL",   selected = NULL, title = "AE Relationship")
  )
)

ui <- fluidPage(
  tags$div(
    style = "padding:6px 12px; background:#fff; border-bottom:1px solid #ddd;",
    tags$h4(style = "color:#0073bb; margin:0 0 6px;",
      "\u26a1 uteals: Arrow predicate pushdown for teal"
    ),
    uiOutput("pushdown_banner")
  ),
  teal_app$ui()
)

server <- function(input, output, session) {
  # reactiveVal updated by ArrowFilteredDataset after every collect()
  pushdown_rv <- shiny::reactiveVal(NULL)

  # Register callbacks — fired inside ArrowFilteredDataset$data_filtered_fun()
  # after dplyr::collect(), i.e. after filters are applied but before the
  # data.frame reaches the module. This is the single collect point.
  local({
    current <- list()
    cb <- function(nm, rows, mb) {
      current[[nm]] <<- list(rows = rows, mb = round(mb, 1))
      pushdown_rv(current)
    }
    register_arrow_collect_callback("ADSL", cb)
    register_arrow_collect_callback("ADAE", cb)
  })

  teal_app$server(input, output, session)

  output$pushdown_banner <- renderUI({
    .pushdown_grid(full_mb, full_rows, full_cols, pushdown_rv())
  })
}

shiny::shinyApp(ui, server, enableBookmarking = "url")
