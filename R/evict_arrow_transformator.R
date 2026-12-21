#' Transformer that evicts collected Arrow data after a period of inactivity
#'
#' @description `r lifecycle::badge("experimental")`
#'
#' A `teal_transform_module` that tracks when a module was last viewed and
#' invalidates the upstream collect reactive after `evict_after_minutes` of
#' inactivity. When the module tab is hidden, Shiny suspends the reactive and
#' R's garbage collector reclaims the collected data.frames. On next visit,
#' `collect_arrow_transformator()` re-collects from parquet automatically.
#'
#' Place this as the **last** entry in a module's `transformators` list,
#' after `collect_arrow_transformator()` and any wrangling transformators.
#'
#' The recommended pattern is:
#' ```r
#' transformators = list(
#'   collect_arrow_transformator(c("ADSL", "ADAE")),
#'   adae_wrangle_transformator(),
#'   evict_arrow_transformator(evict_after_minutes = 15)
#' )
#' ```
#'
#' @section How it works:
#' A `reactivePoll` checks every 30 seconds how many minutes have elapsed
#' since the module was last rendered. When that gap exceeds
#' `evict_after_minutes`:
#' \enumerate{
#'   \item A separate `observe()` fires (independent of tab visibility) and
#'         calls `gc()` to reclaim memory immediately.
#'   \item Registered callbacks are fired with `mb = 0` so live RAM tracking
#'         UI (e.g. the RAM Savings panel) updates downward.
#'   \item The main reactive is invalidated. Because the tab is hidden, Shiny
#'         does not re-run it — the collected data.frames are dereferenced and
#'         freed.
#'   \item When the user reopens the tab, the reactive re-runs,
#'         `collect_arrow_transformator()` re-collects from parquet, and the
#'         eviction timer resets.
#' }
#'
#' @param datasets (`character`) names of the datasets this module collected,
#'   e.g. `c("ADSL", "ADAE")`. Used only to fire the correct eviction
#'   callbacks for the RAM tracking UI. Should match the `datasets` argument
#'   passed to `collect_arrow_transformator()`.
#' @param evict_after_minutes (`numeric(1)`) minutes of inactivity before
#'   collected data is released. Must be >= 0.1. Typical values: 15 for
#'   production, 1-2 for demos.
#' @param poll_interval_seconds (`numeric(1)`) how often to check inactivity.
#'   Defaults to 30 seconds. Lower values increase responsiveness but add
#'   minor server overhead.
#'
#' @return A `teal_transform_module`.
#'
#' @export
evict_arrow_transformator <- function(datasets = NULL,
                                      evict_after_minutes,
                                      poll_interval_seconds = 30) {
  checkmate::assert_character(datasets, null.ok = TRUE, any.missing = FALSE)
  checkmate::assert_number(evict_after_minutes, lower = 0.1)
  checkmate::assert_number(poll_interval_seconds, lower = 1)

  teal::teal_transform_module(
    label = "Evict Arrow",
    ui    = NULL,
    server = function(id, data) {
      evict_datasets <- datasets
      shiny::moduleServer(id, function(input, output, session) {

        # Stamp updated every time this transformator runs (i.e. module renders)
        last_viewed <- shiny::reactiveVal(NULL)

        # Separate invalidation token — incrementing this is the only thing
        # that causes the data reactive to re-run. Keeps eviction logic fully
        # decoupled from the data reactive so they cannot race.
        invalidate_token <- shiny::reactiveVal(0L)

        # Poll every poll_interval_seconds — checks elapsed time since last view
        shiny::observe({
          shiny::invalidateLater(poll_interval_seconds * 1000, session)
          lv <- shiny::isolate(last_viewed())
          if (is.null(lv)) return()
          elapsed <- as.numeric(difftime(Sys.time(), lv, units = "mins"))
          if (elapsed >= evict_after_minutes) {
            shiny::isolate({
              last_viewed(NULL)
              invalidate_token(invalidate_token() + 1L)
            })
            gc(verbose = FALSE)
            if (!is.null(evict_datasets)) {
              for (nm in evict_datasets) {
                if (exists(nm, envir = .arrow_collect_callbacks, inherits = FALSE))
                  get(nm, envir = .arrow_collect_callbacks)(nm, 0L, 0)
              }
            }
          }
        })

        # Main reactive — only depends on invalidate_token (incremented on
        # eviction) and data(). Stamps last_viewed on every execution so the
        # timer resets each time the user views the module.
        shiny::reactive({
          invalidate_token()  # take dependency — invalidates only when eviction fires
          last_viewed(Sys.time())
          data()              # pass data through unchanged
        })
      })
    }
  )
}
