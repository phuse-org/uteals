## Arrow pushdown memory benchmark
## Compares: full collect (standard teal) vs Arrow predicate pushdown (uteals)
## Datasets: ADSL (50k subjects) + ADAE (2M rows, realistic AE density)
##
## Run from the repo root:
##   Rscript inst/benchmark/arrow_memory_benchmark.R
##
## For the interactive teal app, run in an R session:
##   source("inst/benchmark/arrow_memory_benchmark.R")

suppressPackageStartupMessages({
  library(arrow)
  library(dplyr)
})

obj_mb <- function(...) {
  # Sum in-memory size of named objects in the calling environment
  objs <- list(...)
  total <- sum(vapply(objs, function(x) as.numeric(object.size(x)), numeric(1)))
  total / 1e6
}

# ── 1. Simulate data ──────────────────────────────────────────────────────────

set.seed(42)
N_SUBJ <- 50000L
N_AE   <- 2000000L

message(sprintf("Simulating ADSL (%d subjects) and ADAE (%d rows)...", N_SUBJ, N_AE))

ADSL <- data.frame(
  USUBJID  = sprintf("SUBJ-%06d", seq_len(N_SUBJ)),
  ARM      = sample(c("Placebo", "Low Dose", "High Dose"), N_SUBJ, replace = TRUE),
  SEX      = sample(c("M", "F"), N_SUBJ, replace = TRUE),
  RACE     = sample(c("WHITE", "BLACK OR AFRICAN AMERICAN", "ASIAN", "OTHER"),
                    N_SUBJ, replace = TRUE),
  AGE      = as.integer(runif(N_SUBJ, 18, 85)),
  SAFFL    = sample(c("Y", "N"), N_SUBJ, replace = TRUE, prob = c(0.92, 0.08)),
  COUNTRY  = sample(c("USA", "GBR", "DEU", "FRA", "JPN"), N_SUBJ, replace = TRUE),
  WEIGHTBL = round(rnorm(N_SUBJ, 75, 15), 1),
  HEIGHTBL = round(rnorm(N_SUBJ, 170, 10), 1),
  stringsAsFactors = FALSE
)

ADAE <- data.frame(
  USUBJID  = sample(ADSL$USUBJID, N_AE, replace = TRUE),
  AEDECOD  = sample(c("HEADACHE", "NAUSEA", "FATIGUE", "DIZZINESS", "RASH",
                      "VOMITING", "DIARRHOEA", "INSOMNIA", "COUGH", "PYREXIA",
                      "BACK PAIN", "ARTHRALGIA", "ANAEMIA", "DYSPNOEA", "OEDEMA"),
                    N_AE, replace = TRUE),
  AEBODSYS = sample(c("NERVOUS SYSTEM DISORDERS", "GASTROINTESTINAL DISORDERS",
                      "GENERAL DISORDERS", "SKIN AND SUBCUTANEOUS TISSUE DISORDERS",
                      "MUSCULOSKELETAL DISORDERS", "RESPIRATORY DISORDERS",
                      "BLOOD AND LYMPHATIC SYSTEM DISORDERS"),
                    N_AE, replace = TRUE),
  AESER    = sample(c("Y", "N"), N_AE, replace = TRUE, prob = c(0.05, 0.95)),
  AESEV    = sample(c("MILD", "MODERATE", "SEVERE"), N_AE, replace = TRUE,
                    prob = c(0.6, 0.3, 0.1)),
  SAFFL    = sample(c("Y", "N"), N_AE, replace = TRUE, prob = c(0.92, 0.08)),
  ASTDT    = as.Date("2020-01-01") + sample(0:730, N_AE, replace = TRUE),
  stringsAsFactors = FALSE
)

message(sprintf(
  "In-memory size of simulated data — ADSL: %.1f MB  ADAE: %.1f MB",
  obj_mb(ADSL), obj_mb(ADAE)
))

# ── 2. Write Parquet ──────────────────────────────────────────────────────────

parquet_dir <- file.path(tempdir(), "benchmark_parquet")
dir.create(parquet_dir, showWarnings = FALSE)
adsl_path <- file.path(parquet_dir, "ADSL.parquet")
adae_path <- file.path(parquet_dir, "ADAE.parquet")

arrow::write_parquet(ADSL, adsl_path)
arrow::write_parquet(ADAE, adae_path)

message(sprintf(
  "Parquet on disk — ADSL: %.1f MB  ADAE: %.1f MB",
  file.size(adsl_path) / 1e6,
  file.size(adae_path) / 1e6
))

# Free the simulation objects — benchmark starts clean
rm(ADSL, ADAE)
gc(verbose = FALSE)

# ── 3. Standard flow: full collect then filter in R ───────────────────────────

message("\n=== STANDARD FLOW (full collect into R) ===")

t0 <- proc.time()[["elapsed"]]
adsl_full <- arrow::read_parquet(adsl_path)
adae_full <- arrow::read_parquet(adae_path)
t_read <- proc.time()[["elapsed"]] - t0
message(sprintf("  read_parquet both datasets: %.2f s", t_read))

size_full_adsl <- obj_mb(adsl_full)
size_full_adae <- obj_mb(adae_full)
message(sprintf("  ADSL in R memory: %.1f MB", size_full_adsl))
message(sprintf("  ADAE in R memory: %.1f MB", size_full_adae))
message(sprintf("  Total in R memory (both): %.1f MB", size_full_adsl + size_full_adae))

# Simulate teal filter: SAFFL == "Y" on both, AESER == "Y" on ADAE
t0 <- proc.time()[["elapsed"]]
adsl_std <- dplyr::filter(adsl_full, SAFFL == "Y")
adae_std <- dplyr::filter(adae_full, SAFFL == "Y", AESER == "Y")
t_filter <- proc.time()[["elapsed"]] - t0

message(sprintf("  Filter time (R): %.2f s", t_filter))
message(sprintf("  Rows after filter — ADSL: %d  ADAE: %d", nrow(adsl_std), nrow(adae_std)))

# Peak = full unfiltered objects must all be in memory simultaneously
peak_standard_mb <- size_full_adsl + size_full_adae +
  obj_mb(adsl_std) + obj_mb(adae_std)
message(sprintf("  Peak R memory (full + filtered copies): %.1f MB", peak_standard_mb))

rm(adsl_full, adae_full, adsl_std, adae_std)
gc(verbose = FALSE)

# ── 4. Arrow pushdown flow ────────────────────────────────────────────────────

message("\n=== ARROW PUSHDOWN FLOW (uteals) ===")

adsl_ds <- arrow::open_dataset(adsl_path)
adae_ds <- arrow::open_dataset(adae_path)
message(sprintf("  open_dataset objects in R memory: %.4f MB (schema only)",
  obj_mb(adsl_ds) + obj_mb(adae_ds)))

# Mirrors ArrowFilteredDataset$data_filtered_fun
t0 <- proc.time()[["elapsed"]]
adsl_arrow <- adsl_ds |> dplyr::filter(SAFFL == "Y") |> dplyr::collect()
adae_arrow <- adae_ds |>
  dplyr::filter(SAFFL == "Y", AESER == "Y") |>
  dplyr::select(USUBJID, AEDECOD, AEBODSYS, AESER, AESEV, ASTDT) |>
  dplyr::collect()
t_pushdown <- proc.time()[["elapsed"]] - t0

message(sprintf("  Pushdown + collect time: %.2f s", t_pushdown))
message(sprintf("  Rows after filter — ADSL: %d  ADAE: %d",
  nrow(adsl_arrow), nrow(adae_arrow)))

# Peak = only the filtered result is ever in R memory
peak_arrow_mb <- obj_mb(adsl_arrow) + obj_mb(adae_arrow)
message(sprintf("  Peak R memory (filtered results only): %.1f MB", peak_arrow_mb))

# ── 5. Summary ────────────────────────────────────────────────────────────────

message("\n=== MEMORY SUMMARY ===")
message(sprintf("  Standard flow peak R memory : %.1f MB", peak_standard_mb))
message(sprintf("  Arrow pushdown peak R memory: %.1f MB", peak_arrow_mb))
message(sprintf("  Memory saving               : %.1f MB  (%.0f%% reduction)",
  peak_standard_mb - peak_arrow_mb,
  100 * (peak_standard_mb - peak_arrow_mb) / peak_standard_mb
))
message(sprintf("  Filter selectivity          : ADAE %.1f%% rows kept (SAFFL==Y & AESER==Y)",
  100 * nrow(adae_arrow) / (N_AE * 0.92 * 0.05)  # approx expected
))

# ── 6. Interactive teal app ───────────────────────────────────────────────────

if (interactive()) {
  suppressPackageStartupMessages({
    library(uteals)
    library(teal)
    library(teal.data)
    library(teal.modules.clinical)
    library(teal.transform)
  })

  td <- as_arrow_teal_data(
    teal.data::teal_data(
      ADSL = arrow::open_dataset(adsl_path),
      ADAE = arrow::open_dataset(adae_path)
    )
  )

  app <- teal::init(
    data = td,
    modules = list(
      teal.modules.clinical::tm_t_summary(
        label          = "Demographics",
        dataname       = "ADSL",
        arm_var        = teal.transform::choices_selected("ARM", "ARM"),
        summarize_vars = teal.transform::choices_selected(
          c("AGE", "SEX", "RACE", "COUNTRY"), c("AGE", "SEX")
        )
      ),
      teal.modules.clinical::tm_t_events(
        label      = "Adverse Events",
        dataname   = "ADAE",
        arm_var    = teal.transform::choices_selected("ARM", "ARM"),
        llt        = teal.transform::choices_selected("AEDECOD", "AEDECOD"),
        hlt        = teal.transform::choices_selected("AEBODSYS", "AEBODSYS"),
        add_total  = TRUE
      )
    ),
    filter = teal::teal_slices(
      teal::teal_slice("ADSL", "SAFFL", selected = "Y"),
      teal::teal_slice("ADAE", "SAFFL", selected = "Y")
    )
  )

  shiny::runApp(app)
}
