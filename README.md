# Teal with Arrow — POC

Proof of concept demonstrating Apache Arrow + Parquet lazy loading in a Teal
app to reduce R session memory on Posit Connect.

## Repo structure

```
teal-with-arrow/
├── space-app-demo/   # Teal demo app
└── uteals/           # Arrow transformator R package
```

---

## Prerequisites

- R >= 4.2
- `renv` installed (`install.packages("renv")`)
- `devtools` installed (`install.packages("devtools")`)

---

## Step 1 — Load the uteals package

`uteals` provides `collect_arrow_transformator()` and
`evict_arrow_transformator()`. It must be loaded before running the app.

Open `uteals/` as a project in RStudio or Positron, then run:

```r
devtools::load_all()
```

You should see `Loading uteals` with no errors. You only need to do this once
per R session — if you restart R, run it again before launching the app.

---

## Step 2 — Activate renv and restore dependencies

The app manages its own dependencies via `renv`. From an R console:

```r
setwd("space-app-demo")
renv::activate()
renv::restore()
```

Accept any prompts to install packages. This only needs to be done once — on
subsequent sessions `renv` activates automatically via `.Rprofile`.

---

## Step 3 — Run the app

From the `space-app-demo/` directory in R:

```r
shiny::runApp()
```

Or open `space-app-demo/app.R` in Positron / RStudio and click **Run App**.

The app will:
1. Benchmark memory cost of loading all datasets upfront via `readRDS`
2. Open all 6 ADaM datasets as Arrow Parquet files (schemas only — no data in memory)
3. Launch the Teal interface

---

## Step 4 — Explore the app

The app has two top-level tabs:

### All Modules
Standard Teal interface with 4 module groups:
- **Adverse Events** — AE by SOC/PT, AE by severity, AE by max grade
- **Medications** — Prior/concomitant medications
- **Vital Signs** — ADVS summary by visit
- **Laboratory** — ADLB summary and line plot

Navigate to a module tab to trigger lazy loading — data is collected from
Parquet on first render only. After **1 minute of inactivity** on a tab,
the collected data is automatically evicted from memory and will be
re-collected on next visit.

### 🧠 RAM Savings
Live memory tracking panel showing:
- A narrative summary comparing standard vs Arrow memory usage
- A stacked bar chart: Standard (full RDS) vs Arrow (schemas + collected + not yet loaded)
- Per-dataset breakdown tables showing full RDS cost vs narrow Arrow cost

Open several module tabs, then return to the RAM Savings panel to see the
memory figures update in real time.

---

## How it works

| Technique | What it does |
|-----------|-------------|
| **Lazy loading** | `open_dataset()` holds only the Parquet schema at startup. Data is collected into R only when a module first renders. |
| **Column pushdown** | Each module declares only the columns it needs via `register_arrow_select_columns()`. Arrow reads only those columns from the Parquet file. |
| **Eviction** | `evict_arrow_transformator()` releases collected data after 1 minute of inactivity, freeing memory until the tab is revisited. |

The `collect_arrow_transformator()` and `evict_arrow_transformator()` functions
are composable `teal_transform_module` entries — drop them into any module's
`transformators` list alongside standard wrangling transformators.
