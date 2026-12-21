# Arrow POC — How to Test

This demo runs a self-contained Teal app with **50,000 simulated subjects**
to demonstrate Apache Arrow lazy loading, column pushdown, predicate pushdown,
and memory eviction.

No external data files needed — everything is generated at runtime.

## Prerequisites

R >= 4.2 with the following packages installed:

```r
install.packages(c(
  "shiny", "teal", "teal.data", "teal.transform",
  "teal.modules.clinical", "arrow", "dplyr",
  "pharmaverseadam", "pkgload"
))
```

## Step 1 — Clone and load uteals

```bash
git clone https://github.com/VincentTennantyJNJ/uteals.git
cd uteals
git checkout arrow-poc
```

Then in R from the `uteals/` root:

```r
pkgload::load_all()
```

You should see `Loading uteals` with no errors.

## Step 2 — Run the demo app

```r
source("inst/demo/arrow_demo_app.R")
```

This will:

1. Simulate ADSL (50k subjects) and ADAE (~200k rows) in memory
2. Write them to Parquet files in a temp directory
3. Open both datasets as Arrow objects — **schemas only, no data in memory**
4. Launch a Teal app with two AE modules

## Step 3 — What to look for

### Memory banner (top of app)

A grid at the top of the app shows:

| | Standard teal (full collect) | uteals Arrow pushdown | RAM saved |
|---|---|---|---|
| ADSL | ~X MB | pending first render… | — |
| ADAE | ~X MB | pending first render… | — |

At startup both Arrow columns show **"pending first render"** — no data is in memory.

### Lazy loading

Navigate to the **Adverse Events** tab. Watch the banner update — ADSL and ADAE
are now collected from Parquet for the first time. Only the columns registered
via `register_arrow_select_columns()` are read from disk (column pushdown).

Navigate to **AE by Severity**. The banner updates again as that module collects.

### Predicate pushdown

The filter panel has pre-set filters: `SAFFL = Y` and `TRTEMFL = Y`. These are
applied directly to the Arrow object via `dplyr::filter()` **before** `collect()`
— only matching rows are ever pulled into R memory.

Change a filter value and re-render a module. The collect re-runs with the new
predicate pushed down to Parquet.

### Column pushdown

The demo registers a narrow column set for each dataset:

```r
register_arrow_select_columns("ADSL", c("STUDYID", "USUBJID", "ARM", "SEX", "AGE", ...))
register_arrow_select_columns("ADAE", c("STUDYID", "USUBJID", "AEBODSYS", "AEDECOD", ...))
```

Arrow reads only those columns from the Parquet file. The RAM saved column in
the banner shows the reduction vs loading all columns.

### Eviction (optional — add to modules)

To test eviction, add `evict_arrow_transformator()` to a module's `transformators`
list in `arrow_demo_app.R`:

```r
mod_ae <- teal.modules.clinical::tm_t_events(
  ...,
  transformators = list(
    collect_arrow_transformator(datasets = c("ADSL", "ADAE")),
    evict_arrow_transformator(datasets = c("ADSL", "ADAE"), evict_after_minutes = 1)
  )
)
```

Navigate away from the AE tab for 1 minute. Return — the data is re-collected
from Parquet automatically and the banner resets.

## What the demo does NOT include

- The full `space-app-demo` with RAM Savings panel and stacked bar chart —
  that lives in the `teal-with-arrow` POC repo on the JnJ Bitbucket `arrow-poc` branch.
- Production eviction settings (use `evict_after_minutes = 15` for real apps).
