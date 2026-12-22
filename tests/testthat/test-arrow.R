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

testthat::test_that("values read by on_collect do not trigger another collect", {
  td <- teal.data::teal_data(ADSL = mock_arrow_df(data.frame(USUBJID = "S1")))
  n_collects <- 0L
  tm <- NULL
  shiny::isolate({
    log_rv <- shiny::reactiveVal(0L)
    tm <- collect_arrow_transformator("ADSL", on_collect = function(nm, rows, mb) {
      n_collects <<- n_collects + 1L
      if (n_collects > 5L) stop("collect loop")
      log_rv(log_rv() + 1L)
    })
  })
  server <- function(id) {
    shiny::moduleServer(id, function(input, output, session) {
      res <- tm$server("collect", data = shiny::reactive(td))
      shiny::observe(res())
    })
  }
  shiny::testServer(server, {
    session$flushReact()
    session$flushReact()
    testthat::expect_equal(n_collects, 1L)
  })
})

# ---- ArrowFilteredDataset (requires arrow) --------------------------------

arrow_test_adsl <- function() {
  df <- data.frame(
    STUDYID = "ST1",
    USUBJID = sprintf("S%02d", 1:20),
    SEX = rep(c("F", "M"), 10),
    AGE = c(21:39, NA),
    FLAG = rep(c(TRUE, TRUE, FALSE, NA), 5),
    CUTDT = c(as.Date("2024-01-01") + rep(0:3, length.out = 19), NA),
    LONGDT = as.Date("2024-01-01") + 0:19,
    DTM = as.POSIXct("2024-01-01", tz = "UTC") + 3600 * 0:19
  )
  df$ARM <- factor(rep(c("B", "A"), 10), levels = c("B", "A"))
  df
}

arrow_test_adae <- function() {
  data.frame(
    STUDYID = "ST1",
    USUBJID = rep(sprintf("S%02d", 1:20), each = 2),
    AESEQ = rep(1:2, 20),
    AESEV = rep(c("MILD", "SEVERE"), 20)
  )
}

as_arrow_ds <- function(df) {
  path <- tempfile()
  arrow::write_dataset(df, path)
  arrow::open_dataset(path)
}

arrow_test_join_keys <- function() {
  teal.data::join_keys(
    teal.data::join_key("ADSL", "ADSL", c("STUDYID", "USUBJID")),
    teal.data::join_key("ADAE", "ADAE", c("STUDYID", "USUBJID", "AESEQ")),
    teal.data::join_key("ADSL", "ADAE", c("STUDYID", "USUBJID"))
  )
}

testthat::test_that("Arrow filters keep the same rows as data.frame filters", {
  testthat::skip_if_not_installed("arrow")
  slice <- function(...) teal.slice::teal_slice("ADSL", ...)
  dates <- as.Date(c("2024-01-01", "2024-01-02"))
  slices <- list(
    character = slice("SEX", selected = "F"),
    factor = slice("ARM", selected = "A"),
    range = slice("AGE", selected = c(25, 30)),
    range_na = slice("AGE", selected = c(25, 30), keep_na = TRUE),
    logical = slice("FLAG", selected = TRUE),
    one_date = slice("CUTDT", selected = dates[1]),
    two_dates = slice("CUTDT", selected = dates),
    two_dates_na = slice("CUTDT", selected = dates, keep_na = TRUE),
    no_dates = slice("CUTDT", selected = character(0)),
    date_range = slice("LONGDT", selected = as.Date(c("2024-01-03", "2024-01-08"))),
    datetime_range = slice("DTM", selected = as.POSIXct(c("2024-01-01 02:00", "2024-01-01 07:00"), tz = "UTC")),
    expression = teal.slice::teal_slice("ADSL", id = "e", title = "e", expr = "AGE > 30 & SEX == 'M'")
  )
  kept <- function(data, slice) {
    fd <- teal.slice::init_filtered_dataset(data, dataname = "ADSL")
    fd$set_filter_state(teal.slice::teal_slices(slice))
    shiny::isolate(sort(dplyr::collect(fd$get_dataset(filtered = TRUE)())$USUBJID))
  }
  df <- arrow_test_adsl()
  ds <- as_arrow_ds(df)
  for (nm in names(slices)) {
    testthat::expect_equal(kept(ds, slices[[nm]]), kept(df, slices[[nm]]), info = nm)
  }
})

testthat::test_that("the filter panel lets users add filters to Arrow datasets", {
  testthat::skip_if_not_installed("arrow")
  fd <- teal.slice::init_filtered_dataset(as_arrow_ds(arrow_test_adsl()), dataname = "ADSL")
  ui <- as.character(fd$ui_add("add"))
  testthat::expect_match(ui, "var_to_add_container", fixed = TRUE)
  testthat::expect_no_match(ui, "rows", fixed = TRUE)
})

testthat::test_that("filtering the parent restricts Arrow child datasets", {
  testthat::skip_if_not_installed("arrow")
  adsl <- arrow_test_adsl()
  adae <- arrow_test_adae()
  setup <- function(adsl, adae) {
    fd <- teal.slice::init_filtered_data(
      list(ADSL = adsl, ADAE = adae),
      join_keys = arrow_test_join_keys()
    )
    fd$set_filter_state(teal.slice::teal_slices(
      teal.slice::teal_slice("ADSL", "SEX", selected = "F"),
      teal.slice::teal_slice("ADAE", "AESEV", selected = "MILD")
    ))
    fd
  }
  rows <- function(fd) {
    out <- as.data.frame(dplyr::collect(shiny::isolate(fd$get_data("ADAE", filtered = TRUE))))
    out <- out[order(out$USUBJID, out$AESEQ), ]
    rownames(out) <- NULL
    out
  }
  expected <- rows(setup(adsl, adae))
  testthat::expect_equal(nrow(expected), 10L)

  arrow_fd <- setup(as_arrow_ds(adsl), as_arrow_ds(adae))
  testthat::expect_equal(rows(arrow_fd), expected)
  # data.frame parent with Arrow child
  testthat::expect_equal(rows(setup(adsl, as_arrow_ds(adae))), expected)

  # The code shown to users gives the same result.
  env <- new.env()
  env$ADSL <- as_arrow_ds(adsl)
  env$ADAE <- as_arrow_ds(adae)
  for (nm in c("ADSL", "ADAE")) {
    for (cl in shiny::isolate(arrow_fd$get_call(nm))) eval(parse(text = deparse(cl)), env)
  }
  testthat::expect_equal(nrow(dplyr::collect(env$ADAE)), 10L)
})

testthat::test_that("filter cards ignore their own filter and read data only when counts are shown", {
  testthat::skip_if_not_installed("arrow")
  card_values <- function(count_type) {
    fd <- teal.slice::init_filtered_dataset(as_arrow_ds(arrow_test_adsl()), dataname = "ADSL")
    fd$set_filter_state(teal.slice::teal_slices(
      teal.slice::teal_slice("ADSL", "SEX", selected = "F", id = "sex"),
      teal.slice::teal_slice("ADSL", "ARM", selected = "A", id = "arm"),
      count_type = count_type
    ))
    states <- fd$.__enclos_env__$private$get_filter_states()[["filter"]]$.__enclos_env__$private
    shiny::isolate(lapply(states$state_list_get(), function(x) x$.__enclos_env__$private$x_reactive()))
  }
  counted <- card_values("all")
  # All F are in arm B and all M in arm A.
  testthat::expect_equal(unique(counted$sex), "M")
  testthat::expect_equal(unique(as.character(counted$arm)), "B")
  testthat::expect_true(all(vapply(card_values("none"), is.null, logical(1))))
})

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

  # Counts are computed by Arrow, so they are available before any collect.
  shiny::isolate({
    ov0 <- fds$get_filter_overview()
    testthat::expect_equal(ov0$obs, 3L)
    testthat::expect_equal(ov0$obs_filtered, 3L)
    testthat::expect_equal(ov0$subjects_filtered, 2L)
  })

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
