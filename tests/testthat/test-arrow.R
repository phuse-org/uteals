# ---- helpers --------------------------------------------------------------

mock_arrow_df <- function(df, cls = "ArrowTabular") {
  structure(df, class = c(cls, "data.frame"))
}


# ---- input validation -----------------------------------------------------

testthat::test_that("collect_arrow_transformator validates arguments", {
  testthat::expect_error(collect_arrow_transformator(on_collect = "nope"))
  testthat::expect_error(collect_arrow_transformator(evict_after_minutes = 0.05))
  testthat::expect_error(collect_arrow_transformator(poll_interval_seconds = 0.5))
  testthat::expect_error(collect_arrow_transformator(datasets = c("ADSL", NA_character_)))
})

testthat::test_that("register_arrow_select_columns validates arguments", {
  testthat::expect_error(register_arrow_select_columns("", "USUBJID"))
  testthat::expect_error(register_arrow_select_columns("ADSL", character(0)))
  testthat::expect_error(register_arrow_select_columns("ADSL", c("USUBJID", NA_character_)))
})

# ---- collect_arrow_transformator ------------------------------------------

testthat::test_that("collect_arrow_transformator collects only requested datasets without dplyr attached", {
  td <- teal.data::teal_data(
    ADSL = mock_arrow_df(data.frame(USUBJID = c("S1", "S2"), AGE = c(30, 40))),
    ADAE = mock_arrow_df(data.frame(USUBJID = "S1", AEDECOD = "HEADACHE"))
  )

  calls <- list()
  cb <- function(nm, rows, mb) {
    calls[[length(calls) + 1L]] <<- list(nm = nm, rows = rows, mb = mb)
  }

  tm <- collect_arrow_transformator(datasets = "ADSL", on_collect = cb)
  shiny::testServer(tm$server, args = list(data = shiny::reactive(td)), {
    res <- session$returned()
    code <- paste(teal.code::get_code(res), collapse = "\n")
    testthat::expect_s3_class(res[["ADSL"]], "data.frame")
    testthat::expect_match(code, "ADSL <- dplyr::collect\\(ADSL\\)")
    testthat::expect_no_match(code, "dplyr::collect\\(ADAE\\)")
    testthat::expect_length(calls, 1L)
    testthat::expect_equal(calls[[1L]]$nm, "ADSL")
    testthat::expect_equal(calls[[1L]]$rows, 2L)
    testthat::expect_gt(calls[[1L]]$mb, 0)
  })
})

testthat::test_that("collect_arrow_transformator keeps join keys and quotes special column names", {
  reg_env <- uteals:::.arrow_select_columns
  on.exit(rm(list = intersect(c("ADSL", "ADAE"), ls(reg_env)), envir = reg_env), add = TRUE)

  register_arrow_select_columns("ADSL", c("AGE", "col with space"))
  register_arrow_select_columns("ADAE", c("AEDECOD"))

  adsl_df <- data.frame(
    STUDYID = "ST1",
    USUBJID = c("S1", "S2"),
    AGE = c(30, 40),
    EXTRA = c("x", "y"),
    check.names = FALSE
  )
  adsl_df[["col with space"]] <- c(1, 2)

  adae_df <- data.frame(
    STUDYID = "ST1",
    SUBJID_AE = "S1",
    AEDECOD = "HEADACHE",
    EXTRA = "z"
  )

  td <- teal.data::teal_data(
    ADSL = mock_arrow_df(adsl_df),
    ADAE = mock_arrow_df(adae_df)
  )
  teal.data::join_keys(td) <- teal.data::join_keys(
    teal.data::join_key("ADSL", "ADSL", c("STUDYID", "USUBJID")),
    teal.data::join_key("ADSL", "ADAE", c("USUBJID" = "SUBJID_AE"))
  )

  tm <- collect_arrow_transformator(datasets = c("ADSL", "ADAE"))
  shiny::testServer(tm$server, args = list(data = shiny::reactive(td)), {
    res <- session$returned()
    testthat::expect_setequal(names(res[["ADSL"]]), c("AGE", "col with space", "STUDYID", "USUBJID"))
    testthat::expect_setequal(names(res[["ADAE"]]), c("AEDECOD", "SUBJID_AE"))
    testthat::expect_false("EXTRA" %in% names(res[["ADSL"]]))
    testthat::expect_false("EXTRA" %in% names(res[["ADAE"]]))
  })
})

testthat::test_that("collect_arrow_transformator evicts on inactivity and notifies callback", {
  td <- teal.data::teal_data(
    ADSL = mock_arrow_df(data.frame(USUBJID = c("S1", "S2"), AGE = c(30, 40)))
  )

  events <- list()
  cb <- function(nm, rows, mb) {
    events[[length(events) + 1L]] <<- list(nm = nm, rows = rows, mb = mb)
  }

  tm <- collect_arrow_transformator(
    datasets = "ADSL",
    on_collect = cb,
    evict_after_minutes = 0.1,
    poll_interval_seconds = 60
  )

  shiny::testServer(tm$server, args = list(data = shiny::reactive(td)), {
    # Initial collect populates collected_names and last_collected.
    res1 <- session$returned()
    testthat::expect_s3_class(res1[["ADSL"]], "data.frame")
    testthat::expect_equal(evict_token(), 0L)
    testthat::expect_equal(events[[1L]]$rows, 2L)

    # Backdate last_collected past evict_after_minutes and trigger flush.
    last_collected(Sys.time() - 600)
    session$flushReact()

    testthat::expect_equal(evict_token(), 1L)
    testthat::expect_null(last_collected())
    testthat::expect_length(events, 2L)
    testthat::expect_equal(events[[2L]]$nm, "ADSL")
    testthat::expect_equal(events[[2L]]$rows, 0L)
    testthat::expect_equal(events[[2L]]$mb, 0)
  })
})

# ---- ArrowFilteredDataset (requires arrow) --------------------------------

testthat::test_that("ArrowFilteredDataset pushes filters and computes lazy overview", {
  testthat::skip_if_not_installed("arrow")

  tmp <- tempfile(fileext = ".parquet")
  on.exit(unlink(tmp), add = TRUE)
  arrow::write_parquet(
    data.frame(
      USUBJID = c("S1", "S1", "S2"),
      SAFFL = c("Y", "Y", "N"),
      VAL = c(1, 2, 3)
    ),
    tmp
  )

  ds <- arrow::open_dataset(tmp)
  fds <- teal.slice::init_filtered_dataset(ds, dataname = "ADSL", keys = "USUBJID")
  testthat::expect_true(inherits(fds, "ArrowFilteredDataset"))

  # Before collection, overview stays lazy with NA filtered counts.
  shiny::isolate({
    ov0 <- fds$get_filter_overview()
    testthat::expect_equal(ov0$obs, 3L)
    testthat::expect_true(is.na(ov0$obs_filtered))
    testthat::expect_true(is.na(ov0$subjects_filtered))
  })

  # Apply filter slice and trigger collection.
  fds$set_filter_state(teal.slice::teal_slices(
    teal.slice::teal_slice("ADSL", "SAFFL", selected = "Y")
  ))
  shiny::isolate({
    filtered_obj <- fds$get_dataset(filtered = TRUE)()
    testthat::expect_equal(nrow(dplyr::collect(filtered_obj)), 2L)

    ov1 <- fds$get_filter_overview()
    testthat::expect_equal(ov1$obs, 3L)
    testthat::expect_equal(ov1$obs_filtered, 2L)
    testthat::expect_equal(ov1$subjects, 2L)
    testthat::expect_equal(ov1$subjects_filtered, 1L)
  })
})
