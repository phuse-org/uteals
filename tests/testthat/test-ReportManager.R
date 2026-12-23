# Helpers ---------------------------------------------------------------

make_rm <- function(reports_path) {
  shiny::isolate(ReportManager$new(reports_path = reports_path, session = NULL))
}

# A ReportManager whose session has an authenticated user name
make_rm_user <- function(reports_path, user = "alice") {
  session <- list(user = user, token = NULL, onSessionEnded = function(...) NULL)
  shiny::isolate(ReportManager$new(reports_path = reports_path, session = session))
}

make_report_on_disk <- function(reports_path, report_title, df = NULL) {
  report_dir <- file.path(reports_path, report_title)
  dir.create(report_dir, recursive = TRUE)

  card_file <- "card_001.rds"
  saveRDS(if (is.null(df)) list("no_table") else list(df), file.path(report_dir, card_file))

  jsonlite::write_json(
    list(
      name = "teal Reporter", version = "1", id = report_title,
      cards = stats::setNames(
        list(list(name = "card_001", path = card_file)),
        "teal_card"
      ),
      metadata = list()
    ),
    file.path(report_dir, "Report.json"),
    auto_unbox = TRUE
  )
}

# initialize ------------------------------------------------------------

testthat::test_that("initialize sets reports_path field", {
  tmp <- withr::local_tempdir()
  rm <- make_rm(tmp)

  testthat::expect_equal(rm$reports_path, tmp)
})

# list_reports ----------------------------------------------------------

testthat::test_that("list_reports returns one row per report directory", {
  tmp <- withr::local_tempdir()
  dir.create(file.path(tmp, "report_a"))
  dir.create(file.path(tmp, "report_b"))
  rm <- make_rm(tmp)

  result <- shiny::isolate(rm$list_reports())

  testthat::expect_equal(nrow(result), 2L)
  testthat::expect_setequal(result$reports, c("report_a", "report_b"))
})

testthat::test_that("list_reports reads created_by from .creator.rds", {
  tmp <- withr::local_tempdir()
  dir.create(file.path(tmp, "report_x"))
  saveRDS("alice", file.path(tmp, "report_x", ".creator.rds"))
  rm <- make_rm(tmp)

  result <- shiny::isolate(rm$list_reports())

  testthat::expect_equal(result$created_by, "alice")
})

testthat::test_that("list_reports reads locked_by from .lockfile.rds", {
  tmp <- withr::local_tempdir()
  dir.create(file.path(tmp, "locked_report"))
  saveRDS("bob", file.path(tmp, "locked_report", ".lockfile.rds"))
  rm <- make_rm(tmp)

  result <- shiny::isolate(rm$list_reports())

  testthat::expect_equal(result$locked_by, "bob")
})

testthat::test_that("list_reports returns Never for last_rebuild when .rebuild_time.rds absent", {
  tmp <- withr::local_tempdir()
  dir.create(file.path(tmp, "report_no_rebuild"))
  rm <- make_rm(tmp)

  result <- shiny::isolate(rm$list_reports())

  testthat::expect_equal(result$last_rebuild, "Never")
})

# get_abs_report_path ---------------------------------------------------

testthat::test_that("get_abs_report_path concatenates reports_path and title", {
  tmp <- withr::local_tempdir()
  rm <- make_rm(tmp)

  testthat::expect_equal(rm$get_abs_report_path("my_report"), file.path(tmp, "my_report"))
})

# set_current_report_title ----------------------------------------------

testthat::test_that("set_current_report_title sets title from character", {
  tmp <- withr::local_tempdir()
  rm <- make_rm(tmp)

  shiny::isolate(rm$set_current_report_title("my_report"))

  testthat::expect_equal(shiny::isolate(rm$current_report_title()), "my_report")
})

# is_locked_by_other ----------------------------------------------------

testthat::test_that("is_locked_by_other returns FALSE when no lockfile exists", {
  tmp <- withr::local_tempdir()
  dir.create(file.path(tmp, "report_a"))
  rm <- make_rm(tmp)

  result <- shiny::isolate(rm$is_locked_by_other("report_a", verbose = FALSE))

  testthat::expect_false(result)
})

testthat::test_that("is_locked_by_other returns TRUE when lockfile exists and report is not mine", {
  tmp <- withr::local_tempdir()
  dir.create(file.path(tmp, "report_a"))
  saveRDS("other_user", file.path(tmp, "report_a", ".lockfile.rds"))
  rm <- make_rm(tmp)

  result <- shiny::isolate(rm$is_locked_by_other("report_a", verbose = FALSE))

  testthat::expect_true(result)
})

testthat::test_that("is_locked_by_other returns FALSE when report is locked by me", {
  tmp <- withr::local_tempdir()
  dir.create(file.path(tmp, "report_a"))
  user <- ifelse(interactive(), Sys.getenv("USER"), "")
  if (is.null(user) || user == "") user <- "Current User"
  saveRDS(
    user,
    file.path(tmp, "report_a", ".lockfile.rds")
  )
  rm <- make_rm(tmp)
  rm$my_locked_report <- "report_a"

  result <- shiny::isolate(rm$is_locked_by_other("report_a", verbose = FALSE))

  testthat::expect_false(result)
})

# delete_report ---------------------------------------------------------

testthat::test_that("delete_report removes the report directory", {
  testthat::local_mocked_bindings(showNotification = function(...) NULL)
  tmp <- withr::local_tempdir()
  dir.create(file.path(tmp, "to_delete"))
  rm <- make_rm(tmp)

  shiny::isolate(rm$delete_report("to_delete"))

  testthat::expect_false(dir.exists(file.path(tmp, "to_delete")))
})

testthat::test_that("delete_report does not remove a report locked by another user", {
  testthat::local_mocked_bindings(showNotification = function(...) NULL)
  tmp <- withr::local_tempdir()
  dir.create(file.path(tmp, "locked"))
  saveRDS("other_user", file.path(tmp, "locked", ".lockfile.rds"))
  rm <- make_rm(tmp)

  shiny::isolate(rm$delete_report("locked"))

  testthat::expect_true(dir.exists(file.path(tmp, "locked")))
})

# rename_report ---------------------------------------------------------

testthat::test_that("rename_report renames the directory on disk", {
  tmp <- withr::local_tempdir()
  dir.create(file.path(tmp, "old_name"))
  rm <- make_rm(tmp)

  shiny::isolate(rm$rename_report("old_name", "new_name",
    reporter = list(set_id = function(...) NULL, to_jsondir = function(...) NULL)
  ))

  testthat::expect_false(dir.exists(file.path(tmp, "old_name")))
  testthat::expect_true(dir.exists(file.path(tmp, "new_name")))
})

testthat::test_that("rename_report errors when new name already exists", {
  tmp <- withr::local_tempdir()
  dir.create(file.path(tmp, "report_a"))
  dir.create(file.path(tmp, "report_b"))
  rm <- make_rm(tmp)

  testthat::expect_error(
    shiny::isolate(rm$rename_report("report_a", "report_b", reporter = list()))
  )
})

# reset -----------------------------------------------------------------

testthat::test_that("reset sets current_report_title to NULL", {
  tmp <- withr::local_tempdir()
  rm <- make_rm(tmp)
  shiny::isolate(rm$current_report_title("some_report"))

  shiny::isolate(rm$reset())

  testthat::expect_null(shiny::isolate(rm$current_report_title()))
})

testthat::test_that("reset sets read_only_mode to FALSE", {
  tmp <- withr::local_tempdir()
  rm <- make_rm(tmp)
  shiny::isolate(rm$read_only_mode(TRUE))

  shiny::isolate(rm$reset())

  testthat::expect_false(shiny::isolate(rm$read_only_mode()))
})

# release_lock ----------------------------------------------------------

testthat::test_that("release_lock removes the lockfile", {
  testthat::local_mocked_bindings(showNotification = function(...) NULL)
  tmp <- withr::local_tempdir()
  dir.create(file.path(tmp, "report_a"))
  saveRDS("me", file.path(tmp, "report_a", ".lockfile.rds"))
  rm <- make_rm(tmp)
  rm$my_locked_report <- "report_a"

  shiny::isolate(rm$release_lock("report_a"))

  testthat::expect_false(file.exists(file.path(tmp, "report_a", ".lockfile.rds")))
})

testthat::test_that("release_lock sets my_locked_report to NULL", {
  testthat::local_mocked_bindings(showNotification = function(...) NULL)
  tmp <- withr::local_tempdir()
  dir.create(file.path(tmp, "report_a"))
  saveRDS("me", file.path(tmp, "report_a", ".lockfile.rds"))
  rm <- make_rm(tmp)
  rm$my_locked_report <- "report_a"

  shiny::isolate(rm$release_lock("report_a"))

  testthat::expect_null(rm$my_locked_report)
})

# get_report_size_bytes ------------------------------------------------

testthat::test_that("get_report_size_bytes returns 0 when Report.json absent", {
  tmp <- withr::local_tempdir()
  dir.create(file.path(tmp, "empty_report"))
  rm <- make_rm(tmp)

  result <- shiny::isolate(rm$get_report_size_bytes("empty_report"))

  testthat::expect_equal(result, 0)
})

testthat::test_that("get_report_size_bytes sums sizes of referenced card files only", {
  tmp <- withr::local_tempdir()
  df <- data.frame(a = 1:3)
  make_report_on_disk(tmp, "sized_report", df)
  rm <- make_rm(tmp)

  result <- shiny::isolate(rm$get_report_size_bytes("sized_report"))

  card_file <- file.path(tmp, "sized_report", "card_001.rds")
  testthat::expect_equal(result, file.size(card_file))
})

# list_reports size column ----------------------------------------------

testthat::test_that("list_reports includes a size column", {
  tmp <- withr::local_tempdir()
  dir.create(file.path(tmp, "report_a"))
  rm <- make_rm(tmp)

  result <- shiny::isolate(rm$list_reports())

  testthat::expect_true("size" %in% names(result))
})

# orphan cleanup --------------------------------------------------------

testthat::test_that("save_report_files removes orphaned .rds files after re-save", {
  skip_if_not_installed("teal.reporter")
  testthat::local_mocked_bindings(showNotification = function(...) NULL)

  tmp <- withr::local_tempdir()
  rm <- make_rm(tmp)

  reporter <- teal.reporter::Reporter$new()
  card <- teal.reporter::teal_card("hello")
  reporter$append_cards(card)

  # First save
  shiny::isolate(rm$save_report_files("orphan_test", reporter))
  files_after_first <- list.files(file.path(tmp, "orphan_test"), pattern = "\\.rds$")

  # Second save (teal.reporter writes new files; orphan cleanup should remove old ones)
  shiny::isolate(rm$save_report_files("orphan_test", reporter))
  files_after_second <- list.files(file.path(tmp, "orphan_test"), pattern = "\\.rds$")

  # After cleanup the count should not grow
  testthat::expect_lte(length(files_after_second), length(files_after_first) + 1L)
})

testthat::test_that("save cleanup keeps .rds files that are not teal.reporter card files", {
  skip_if_not_installed("teal.reporter")
  testthat::local_mocked_bindings(showNotification = function(...) NULL)

  tmp <- withr::local_tempdir()
  rm <- make_rm(tmp)
  reporter <- teal.reporter::Reporter$new()
  reporter$append_cards(teal.reporter::teal_card("hello"))
  shiny::isolate(rm$save_report_files("keep_test", reporter))

  report_dir <- file.path(tmp, "keep_test")
  saveRDS("extra", file.path(report_dir, "extra_data.rds"))
  saveRDS("stale card", file.path(report_dir, "file0abc123.rds"))

  shiny::isolate(rm$save_report_files("keep_test", reporter))

  testthat::expect_true(file.exists(file.path(report_dir, "extra_data.rds")))
  testthat::expect_true(file.exists(file.path(report_dir, "code.rds")))
  testthat::expect_false(file.exists(file.path(report_dir, "file0abc123.rds")))
})

# Report.json in an unexpected format -----------------------------------

write_json_without_paths <- function(reports_path, report_title) {
  report_dir <- file.path(reports_path, report_title)
  dir.create(report_dir, recursive = TRUE)
  saveRDS("card", file.path(report_dir, "file0abc123.rds"))
  jsonlite::write_json(
    list(id = report_title, cards = list(list(name = "card_001"))),
    file.path(report_dir, "Report.json"),
    auto_unbox = TRUE
  )
  report_dir
}

testthat::test_that("list_reports works when a card in Report.json has no path", {
  tmp <- withr::local_tempdir()
  write_json_without_paths(tmp, "legacy")

  rm <- make_rm(tmp)
  result <- shiny::isolate(rm$list_reports())

  testthat::expect_identical(result$reports, "legacy")
  testthat::expect_identical(shiny::isolate(rm$get_report_size_bytes("legacy")), 0)
})

testthat::test_that("orphan cleanup removes nothing when a card in Report.json has no path", {
  tmp <- withr::local_tempdir()
  report_dir <- write_json_without_paths(tmp, "legacy")
  rm <- make_rm(tmp)

  rm$.__enclos_env__$private$cleanup_orphaned_rds(report_dir, "file0abc123.rds")

  testthat::expect_true(file.exists(file.path(report_dir, "file0abc123.rds")))
})

# lock ownership --------------------------------------------------------

testthat::test_that("a lock taken by one session is not the lock of another session of the same user", {
  testthat::local_mocked_bindings(showNotification = function(...) NULL)
  tmp <- withr::local_tempdir()
  dir.create(file.path(tmp, "report_a"))
  rm1 <- make_rm_user(tmp)
  rm2 <- make_rm_user(tmp)

  rm1$.__enclos_env__$private$lock_report("report_a")

  testthat::expect_identical(rm1$lock_status("report_a"), "mine")
  testthat::expect_identical(rm2$lock_status("report_a"), "same_user")
  testthat::expect_false(shiny::isolate(rm1$is_locked_by_other("report_a", verbose = FALSE)))
  testthat::expect_true(shiny::isolate(rm2$is_locked_by_other("report_a", verbose = FALSE)))
  testthat::expect_null(rm2$my_locked_report)
})

testthat::test_that("a legacy lockfile with only a user name is not reclaimed silently", {
  testthat::local_mocked_bindings(showNotification = function(...) NULL)
  tmp <- withr::local_tempdir()
  dir.create(file.path(tmp, "report_a"))
  saveRDS("Current User", file.path(tmp, "report_a", ".lockfile.rds"))
  rm <- make_rm(tmp)

  testthat::expect_true(shiny::isolate(rm$is_locked_by_other("report_a", verbose = FALSE)))
  testthat::expect_identical(shiny::isolate(rm$list_reports())$locked_by, "Current User")
  testthat::expect_null(rm$my_locked_report)
})

testthat::test_that("is_locked_by_other does not change my_locked_report", {
  testthat::local_mocked_bindings(showNotification = function(...) NULL)
  tmp <- withr::local_tempdir()
  dir.create(file.path(tmp, "report_a"))
  dir.create(file.path(tmp, "report_b"))
  rm_other <- make_rm(tmp)
  rm_other$.__enclos_env__$private$lock_report("report_b")
  rm <- make_rm(tmp)
  rm$.__enclos_env__$private$lock_report("report_a")

  shiny::isolate(rm$is_locked_by_other("report_b", verbose = FALSE))

  testthat::expect_identical(rm$my_locked_report, "report_a")
})

testthat::test_that("session cleanup does not remove a lock held by another session", {
  testthat::local_mocked_bindings(showNotification = function(...) NULL)
  tmp <- withr::local_tempdir()
  dir.create(file.path(tmp, "report_a"))
  rm1 <- make_rm(tmp)
  rm2 <- make_rm(tmp)
  rm1$.__enclos_env__$private$lock_report("report_a")
  rm2$my_locked_report <- "report_a"

  rm2$.__enclos_env__$private$unlock_report("report_a")

  testthat::expect_true(file.exists(file.path(tmp, "report_a", ".lockfile.rds")))
  testthat::expect_null(rm2$my_locked_report)
})

testthat::test_that("release_lock releases the user's own lock left by another session", {
  testthat::local_mocked_bindings(showNotification = function(...) NULL)
  tmp <- withr::local_tempdir()
  dir.create(file.path(tmp, "report_a"))
  rm_old <- make_rm_user(tmp)
  rm_old$.__enclos_env__$private$lock_report("report_a")
  rm <- make_rm_user(tmp)

  shiny::isolate(rm$release_lock("report_a"))

  testthat::expect_false(file.exists(file.path(tmp, "report_a", ".lockfile.rds")))
})

testthat::test_that("unlock_report_public unlocks the user's own lock left by another session", {
  testthat::local_mocked_bindings(showNotification = function(...) NULL)
  tmp <- withr::local_tempdir()
  dir.create(file.path(tmp, "report_a"))
  rm_old <- make_rm_user(tmp)
  rm_old$.__enclos_env__$private$lock_report("report_a")
  rm <- make_rm_user(tmp)

  shiny::isolate(rm$unlock_report_public("report_a"))

  testthat::expect_false(file.exists(file.path(tmp, "report_a", ".lockfile.rds")))
})

testthat::test_that("without an authenticated user, another session's lock is never 'same_user'", {
  testthat::local_mocked_bindings(showNotification = function(...) NULL)
  tmp <- withr::local_tempdir()
  dir.create(file.path(tmp, "report_a"))
  rm_a <- make_rm(tmp)
  rm_a$.__enclos_env__$private$lock_report("report_a")
  rm_b <- make_rm(tmp)

  testthat::expect_identical(rm_b$lock_status("report_a"), "other")

  shiny::isolate(rm_b$release_lock("report_a"))

  testthat::expect_true(file.exists(file.path(tmp, "report_a", ".lockfile.rds")))
})

testthat::test_that("an empty or corrupt lock file counts as no lock", {
  testthat::local_mocked_bindings(showNotification = function(...) NULL)
  tmp <- withr::local_tempdir()
  dir.create(file.path(tmp, "report_a"))
  file.create(file.path(tmp, "report_a", ".lockfile.rds"))
  rm <- make_rm(tmp)

  testthat::expect_identical(rm$lock_status("report_a"), "none")
  testthat::expect_false(shiny::isolate(rm$is_locked_by_other("report_a", verbose = FALSE)))
  testthat::expect_true(is.na(shiny::isolate(rm$list_reports())$locked_by))

  rm$.__enclos_env__$private$lock_report("report_a")
  testthat::expect_identical(rm$lock_status("report_a"), "mine")
})

testthat::test_that("orphan cleanup only removes the given candidate files", {
  tmp <- withr::local_tempdir()
  report_dir <- file.path(tmp, "report_a")
  dir.create(report_dir)
  for (f in c("file0aaa.rds", "file0bbb.rds", "file0ccc.rds")) saveRDS(f, file.path(report_dir, f))
  jsonlite::write_json(
    list(id = "report_a", cards = list(list(name = "card_001", path = "file0aaa.rds"))),
    file.path(report_dir, "Report.json"),
    auto_unbox = TRUE
  )
  rm <- make_rm(tmp)

  # file0ccc.rds stands for a card file another session wrote after the snapshot was taken
  rm$.__enclos_env__$private$cleanup_orphaned_rds(report_dir, c("file0aaa.rds", "file0bbb.rds"))

  testthat::expect_true(file.exists(file.path(report_dir, "file0aaa.rds")))
  testthat::expect_false(file.exists(file.path(report_dir, "file0bbb.rds")))
  testthat::expect_true(file.exists(file.path(report_dir, "file0ccc.rds")))
})

testthat::test_that("release_lock on the current report makes it read-only", {
  testthat::local_mocked_bindings(showNotification = function(...) NULL)
  tmp <- withr::local_tempdir()
  dir.create(file.path(tmp, "report_a"))
  rm <- make_rm(tmp)
  rm$.__enclos_env__$private$lock_report("report_a")
  shiny::isolate(rm$current_report_title("report_a"))

  shiny::isolate(rm$release_lock("report_a"))

  testthat::expect_true(shiny::isolate(rm$read_only_mode()))
})

# auto-save after load --------------------------------------------------

testthat::test_that("auto-save does not re-save a report right after loading it, but saves later changes", {
  skip_if_not_installed("teal.reporter")
  testthat::local_mocked_bindings(
    showNotification = function(...) NULL,
    withProgress = function(expr, ...) expr,
    incProgress = function(...) NULL
  )
  tmp <- withr::local_tempdir()

  rm_setup <- make_rm(tmp)
  src <- teal.reporter::Reporter$new()
  src$append_cards(teal.reporter::teal_card("hello"))
  shiny::isolate(rm_setup$save_report_files("loaded", src))
  shiny::isolate(rm_setup$release_lock("loaded"))

  card_files <- function() {
    sort(list.files(file.path(tmp, "loaded"), pattern = "^file[0-9a-f]+\\.rds$"))
  }
  before <- card_files()
  reporter <- teal.reporter::Reporter$new()

  shiny::testServer(
    function(input, output, session) {
      rm <- ReportManager$new(reports_path = tmp, session = session)
      rm$auto_save_observer(reporter)
    },
    {
      rm$load_report("loaded", reporter)
      session$flushReact()
      testthat::expect_identical(card_files(), before)

      reporter$append_cards(teal.reporter::teal_card("world"))
      session$flushReact()
      testthat::expect_false(identical(card_files(), before))
    }
  )
})

# export_tables_to_csv --------------------------------------------------

testthat::test_that("export_tables_to_csv returns character(0) when report has no tables", {
  tmp <- withr::local_tempdir()
  make_report_on_disk(tmp, "no_tables")
  rm <- make_rm(tmp)

  result <- shiny::isolate(rm$export_tables_to_csv("no_tables", file.path(tmp, "out")))

  testthat::expect_equal(result, character(0))
})

testthat::test_that("export_tables_to_csv writes a CSV and returns its path", {
  tmp <- withr::local_tempdir()
  df <- data.frame(a = 1:3, b = c("x", "y", "z"), stringsAsFactors = FALSE)
  make_report_on_disk(tmp, "report_with_table", df)
  rm <- make_rm(tmp)
  out_dir <- file.path(tmp, "out")

  result <- shiny::isolate(rm$export_tables_to_csv("report_with_table", out_dir))

  testthat::expect_length(result, 1L)
  testthat::expect_true(file.exists(result[[1L]]))
  written <- utils::read.csv(result[[1L]], header = FALSE, stringsAsFactors = FALSE)
  testthat::expect_equal(nrow(written), 3L)
})

testthat::test_that("export_tables_to_csv creates output_dir when it does not exist", {
  tmp <- withr::local_tempdir()
  make_report_on_disk(tmp, "report_dir_test", data.frame(x = 1:2))
  rm <- make_rm(tmp)
  out_dir <- file.path(tmp, "new_subdir", "csv_out")

  shiny::isolate(rm$export_tables_to_csv("report_dir_test", out_dir))

  testthat::expect_true(dir.exists(out_dir))
})

testthat::test_that("export_tables_to_csv writes one CSV per card when multiple cards contain tables", {
  tmp <- withr::local_tempdir()
  report_dir <- file.path(tmp, "multi_card")
  dir.create(report_dir)
  saveRDS(list(data.frame(a = 1:2)), file.path(report_dir, "card_1.rds"))
  saveRDS(list(data.frame(b = 3:4)), file.path(report_dir, "card_2.rds"))
  jsonlite::write_json(
    list(
      name = "teal Reporter", version = "1", id = "multi_card",
      cards = list(
        teal_card   = list(name = "card_001", path = "card_1.rds"),
        teal_card.1 = list(name = "card_002", path = "card_2.rds")
      ),
      metadata = list()
    ),
    file.path(report_dir, "Report.json"),
    auto_unbox = TRUE
  )
  rm <- make_rm(tmp)

  result <- shiny::isolate(rm$export_tables_to_csv("multi_card", file.path(tmp, "out_multi")))

  testthat::expect_length(result, 2L)
  testthat::expect_true(all(file.exists(result)))
})

testthat::test_that("auto-save switches to read-only when the lock was taken by another session", {
  skip_if_not_installed("teal.reporter")
  notifications <- character(0)
  testthat::local_mocked_bindings(
    showNotification = function(ui, ...) notifications <<- c(notifications, ui),
    withProgress = function(expr, ...) expr,
    incProgress = function(...) NULL
  )
  tmp <- withr::local_tempdir()

  rm_setup <- make_rm(tmp)
  src <- teal.reporter::Reporter$new()
  src$append_cards(teal.reporter::teal_card("hello"))
  shiny::isolate(rm_setup$save_report_files("taken", src))
  shiny::isolate(rm_setup$release_lock("taken"))

  card_files <- function() {
    sort(list.files(file.path(tmp, "taken"), pattern = "^file[0-9a-f]+\\.rds$"))
  }
  reporter <- teal.reporter::Reporter$new()
  rm_other <- make_rm(tmp)

  shiny::testServer(
    function(input, output, session) {
      rm <- ReportManager$new(reports_path = tmp, session = session)
      rm$auto_save_observer(reporter)
    },
    {
      rm$load_report("taken", reporter)
      session$flushReact()
      testthat::expect_identical(rm$lock_status("taken"), "mine")

      # Another session forcibly unlocks the report and takes the lock
      shiny::isolate(rm_other$unlock_report_public("taken"))
      rm_other$.__enclos_env__$private$lock_report("taken")
      before <- card_files()

      reporter$append_cards(teal.reporter::teal_card("world"))
      session$flushReact()

      testthat::expect_true(shiny::isolate(rm$read_only_mode()))
      testthat::expect_null(rm$my_locked_report)
      testthat::expect_identical(card_files(), before)
      testthat::expect_true(any(grepl("no longer hold the lock", notifications)))
    }
  )
})

testthat::test_that("load_report refreshes available_reports with the lock just taken", {
  skip_if_not_installed("teal.reporter")
  testthat::local_mocked_bindings(showNotification = function(...) NULL)
  tmp <- withr::local_tempdir()

  rm_setup <- make_rm(tmp)
  src <- teal.reporter::Reporter$new()
  src$append_cards(teal.reporter::teal_card("hello"))
  shiny::isolate(rm_setup$save_report_files("listed", src))
  shiny::isolate(rm_setup$release_lock("listed"))

  rm <- make_rm(tmp)
  testthat::expect_true(is.na(shiny::isolate(rm$available_reports())$locked_by))

  shiny::isolate(rm$load_report("listed", teal.reporter::Reporter$new()))

  testthat::expect_identical(shiny::isolate(rm$available_reports())$locked_by, "Current User")
})

# rebuild_report --------------------------------------------------------

testthat::test_that("rebuild_report works without attaching teal.reporter", {
  skip_if_not_installed("teal.reporter")
  testthat::local_mocked_bindings(showNotification = function(...) NULL)
  tmp <- withr::local_tempdir()

  rm <- make_rm(tmp)
  rep <- teal.reporter::Reporter$new()
  lyt <- rtables::analyze(
    rtables::split_rows_by(rtables::basic_table(), "Species"),
    "Sepal.Length"
  )
  initial_tbl <- rtables::build_table(lyt, utils::head(datasets::iris, 3))
  rebuilt_tbl <- rtables::build_table(lyt, datasets::iris)
  code <- paste0(
    "rtables::build_table(",
    "rtables::analyze(",
    "rtables::split_rows_by(rtables::basic_table(), 'Species'), ",
    "'Sepal.Length'), ",
    "datasets::iris)"
  )
  rep$append_cards(teal.reporter::teal_card(teal.reporter::code_chunk(code), initial_tbl))
  shiny::isolate(rm$save_report_files("rebuild_test", rep))

  testthat::expect_false("package:teal.reporter" %in% search())
  utils::capture.output(result <- shiny::isolate(rm$rebuild_report("rebuild_test", rep)))

  testthat::expect_false(identical(result$last_rebuild, "Never"))
  testthat::expect_equal(rep$get_cards()[[1L]][[2L]], rebuilt_tbl)
})
