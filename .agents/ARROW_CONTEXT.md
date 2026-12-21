# Arrow + Parquet Lazy Loading in Teal — POC Context

## What this POC is doing and why

**Problem**: In a standard Teal app deployed on Posit Connect, all ADaM datasets
are loaded into R session memory at startup via `readRDS` — before any user has
clicked anything. For a study with 5,000 subjects across 6 ADaM datasets this is
a significant upfront memory cost that scales poorly with concurrent users on a
shared server.

**Solution**: Replace upfront `readRDS` loading with Apache Arrow lazy loading
backed by Parquet files, combined with two additional memory optimisations:

1. **Lazy loading** — `open_dataset()` opens each dataset at startup holding only
   the schema (near-zero memory). Data is collected into R only when a user
   navigates to a module for the first time.

2. **Column pushdown** — each module declares only the columns it needs via
   `register_arrow_select_columns()`. Arrow reads only those columns from the
   Parquet file, so collected data is narrower than the full dataset.

3. **Eviction** — passing `evict_after_minutes` to
   `collect_arrow_transformator()` releases collected data from memory after a
   configurable period of inactivity. When the user returns to a tab, data is
   re-collected from Parquet automatically.

**Goal**: Demonstrate to stakeholders that this architecture is viable for
production Teal apps on Posit Connect, with quantified memory savings that update
live as the demo is explored.

---

## What this POC is NOT

- **Not a rewrite of teal modules for Arrow.** Modules (`tm_t_summary_by_j`,
  `tm_t_events_j`, etc.) expect plain `data.frame`s. They receive exactly that —
  collect happens inside the transformator pipeline before the module sees the data.

- **Not Arrow-native aggregation.** The pushdown stops at `collect()`.
  Aggregations run on the collected `data.frame` in R memory as normal.

- **Not a per-module column selector at the filter level.** Column pruning is
  registered globally per dataset — all modules sharing a dataset share the same
  column set (the union of all their needs).

---

## Architecture — Filter pushdown + Transformator collect/evict

This POC pairs two components:

- **Filter pushdown (`ArrowFilteredDataset` / `ArrowFilterStates`)** —
  registered via `S3method(teal.slice::init_filtered_dataset, ...)` for Arrow
  `Table` and `Dataset` objects. Filter predicates are pushed down via
  `dplyr::filter()` before collection; unsupported filter expressions fail
  loudly instead of returning unfiltered data.
- **Lazy collect, column pushdown, and eviction (`collect_arrow_transformator`)** —
  a `teal_transform_module` placed first in each module's `transformators` list.
  It collects only the requested datasets, pushes registered column selections
  (plus `teal.data::join_keys()`) down to Parquet using base R `|>`, accepts a
  session-scoped `on_collect` callback, and optionally evicts collected data
  after `evict_after_minutes` of inactivity by invalidating its own reactive.

### Data loading

Six ADaM datasets are opened as Arrow Parquet files at app startup via
`open_dataset()`. Only the schema is held in memory — no rows are read.

```r
td <- teal_data()
td <- within(td, {
  ADSL <- arrow::open_dataset("data/parquet/adsl.parquet")
  ADAE <- arrow::open_dataset("data/parquet/adae.parquet")
  # ... etc
})
```

### collect_arrow_transformator

A `teal_transform_module` placed first in each module's `transformators` list.
On first render it:

1. Detects which objects in `data()` are Arrow datasets
2. Checks the `.arrow_select_columns` registry for registered column selections
3. Generates and evaluates `dataset %>% dplyr::select(any_of(cols)) %>% dplyr::collect()`
   via `teal.code::eval_code()` — Arrow reads only the registered columns from
   the Parquet file (column pushdown)
4. Fires the session-scoped `on_collect(name, nrow, mb)` callback so the RAM
   panel updates reactively (without global cross-session state)

```r
transformators = list(
  collect_arrow_transformator(
    datasets = c("ADSL", "ADAE"),
    on_collect = on_collect_cb,
    evict_after_minutes = 1
  ),
  adae_wrangle_transformator()
)
```

### Eviction (built into `collect_arrow_transformator`)

When `evict_after_minutes` is provided, `collect_arrow_transformator()` polls
every `poll_interval_seconds`. When inactivity is detected:

1. Resets `last_collected` to `NULL` and increments an internal `evict_token`
2. Invalidates `collect_arrow_transformator()`'s own reactive so Shiny clears
   the cached collected `data.frame`s (`.value <<- NULL`) and cascades
   invalidation downstream; because the tab is hidden, it is not re-run until
   the next visit
3. Calls `gc(verbose = FALSE)` to reclaim memory immediately
4. Fires the session-scoped `on_collect(name, 0L, 0)` callback so the RAM panel
   updates downward

On next visit the reactive re-runs, re-collects from Parquet, and resets the
inactivity timer.

### Column pushdown

Column selections are registered in `app.R` before `shinyApp()` runs:

```r
register_arrow_select_columns("ADAE", c(
  "STUDYID", "USUBJID", "AETERM", "AEDECOD", "AEBODSYS",
  "AESEV", "AETOXGR", "TRTEMFL", "TRT01A", ...
))
```

`collect_arrow_transformator` checks this registry and injects
`dplyr::select(any_of(cols))` before `collect()`. Parquet's columnar format
means only the registered column chunks are read from disk — unregistered
columns are never touched.

### Wrangling transformators

Per-dataset wrangling transformators (`adae_wrangle_transformator()`,
`advs_wrangle_transformator()`, etc.) run after collect and fix factor levels,
types, and any structural issues specific to each dataset. These are plain
`teal_transform_module` functions in `mods/wrangle_transformators.r`.

### RAM panel

A dedicated `bslib` panel (`mods/ram_panel_module.r`) tracks memory live:

- **Narrative** — two sentences describing the standard cost, Arrow startup
  cost, current in-memory footprint, and total saving broken into lazy loading
  and column pushdown components
- **Stacked bar chart** — Standard vs Arrow as a direct memory comparison.
  Arrow bar is segmented into: schemas at startup (blue), collected in memory
  (red), not yet loaded / saved (green)
- **Tables** — per-dataset RDS cost breakdown and Arrow collect log with full
  RDS cost vs narrow Arrow cost vs pushdown saving per dataset

Callbacks registered inside `srv_app` update a `collect_log` reactiveVal
whenever a dataset is collected or evicted, driving all reactive outputs.

---

## Key design decisions

**Why keep eviction inside `collect_arrow_transformator()`?**
A separate downstream transformator cannot invalidate the upstream reactive
that caches the collected `data.frame`s. Incrementing `evict_token` inside
`collect_arrow_transformator()` itself clears Shiny's cached value so memory is
actually reclaimed and revisited tabs re-collect from Parquet.

**Why session-scoped `on_collect` instead of a package-level callback env?**
A package-level environment is shared across all concurrent users in one Posit
Connect R worker, causing cross-session overwrites and memory leaks. Passing
`on_collect` (reading `shiny::getDefaultReactiveDomain()$userData`) keeps
callbacks strictly per session.

**Why `ArrowFilteredDataset` + transformators together?**
`ArrowFilteredDataset` / `ArrowFilterStates` handle filter-panel predicate
pushdown before collection, while `collect_arrow_transformator()` owns lazy
collection, column pushdown (preserving `join_keys`), `select`/`collect` in
Show R Code, and eviction.

**Why global column registration not per-module?**
The transformator receives `data()` which already contains the Arrow dataset.
A global registry keyed by dataset name is the simplest correct hook — each
module's column needs are declared once in `app.R` as the union of all modules
sharing that dataset.

---

## Files

| File | Purpose |
|------|---------|
| `R/arrow_filtered_dataset.R` | `ArrowFilteredDataset` + `teal.slice::init_filtered_dataset` S3 methods for predicate pushdown |
| `R/arrow_filter_states.R` | `ArrowFilterStates` — builds filter UI per column from Arrow |
| `R/collect_arrow_transformator.R` | `collect_arrow_transformator()`, `.arrow_select_columns`, and `register_arrow_select_columns()` — lazy collect, column pushdown (with `join_keys`), and built-in eviction |
| `space-app-demo/app.R` | App entry point — RDS benchmark, Arrow startup, column registrations, UI/server |
| `space-app-demo/data_processing/create_teal_data.R` | `teal_data()` constructor with 6 `open_dataset()` calls |
| `space-app-demo/mods/mods.R` | All 7 teal modules with transformator lists |
| `space-app-demo/mods/wrangle_transformators.r` | Per-dataset wrangling transformators |
| `space-app-demo/mods/ram_panel_module.r` | Live RAM tracking UI module |
| `space-app-demo/data/parquet/` | 5k subject Parquet files (ADSL, ADAE, ADCM, ADVS, ADLB, ADEX) |

---

## Known limitations

| Issue | Impact |
|-------|--------|
| Column selections are global, not per-module | Must register the union of all modules' column needs per dataset |
| teal filter panel counts unavailable before first collect | Filter badges show no counts until a module is opened |
| Eviction resets all datasets for a module together | Cannot evict ADAE independently of ADSL within the same module |

---

## Next steps

1. Test on Posit Connect with concurrent users to quantify server-level memory saving
2. Explore per-module column selection via a more granular registry key
3. Review architecture with Nik Burkoff, Peyman, Konrad
