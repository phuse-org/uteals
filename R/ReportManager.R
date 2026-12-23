#' @title `ReportManager` Object
#' @description
#' This can be used to manage state of report, load and save them into file
#' It will create `shiny::reactiveVal` variables and load report list from `report_path`
#' @keywords internal
ReportManager <- R6::R6Class("ReportManager", # nolint: object_name_linter
  public = list(
    #' @field reports_path (`character(1)`)\cr
    #' An absolute path to a folder where reports are stored
    reports_path = "reports",

    #' @field current_report_title (`character(1)`)\cr
    #' `reactiveVal` field that stores current report title
    current_report_title = NULL,

    #' @field available_reports (`list()`)\cr
    #' `reactiveVal` field that stores a list of available reports
    available_reports = list(),

    #' @field my_locked_report (`character(1)`)\cr
    #' `reactiveVal` field that stores currently locked report title
    my_locked_report = NULL,

    #' @field read_only_mode (`logical(1)`)\cr
    #' `reactiveVal` field that indicates if current report is in read-only mode
    read_only_mode = NULL,

    #' @field session
    #' Placeholder for Shiny session object
    session = NULL,

    #' Initialize `ReportManager`
    #' @description
    #' This can be used to manage state of report, load and save them into file
    #' It will create `shiny::reactiveVal` variables and load report list from `reports_path`
    #' @param reports_path (character) An absolute path to where reports are stored
    #' @param session Session object passed from `moduleServer`
    #'
    #' @return `ReportManager` object
    initialize = function(reports_path, session) {
      self$reports_path <- reports_path
      if (!dir.exists(reports_path)) {
        dir.create(reports_path)
      }
      self$session <- session
      private$.lock_token <- if (!is.null(session$token)) {
        as.character(session$token)
      } else {
        paste(Sys.getpid(), format(Sys.time(), "%Y%m%d%H%M%OS6"), basename(tempfile("")), sep = "-")
      }
      self$available_reports <- shiny::reactiveVal(list())
      self$current_report_title <- shiny::reactiveVal(NULL)
      self$read_only_mode <- shiny::reactiveVal(FALSE)
      self$list_reports()

      # Register cleanup if session is provided
      if (!is.null(session)) {
        private$register_cleanup()
      }
    },

    #' List available reports from objects' `reports_path`
    #'
    #' @return `data.frame` with fields `reports`, `created_by`, `locked_by`, and `last_rebuild`
    list_reports = function() {
      reports <- list.files(self$reports_path, full.names = FALSE)

      if (length(reports) == 0) {
        reports_df <- data.frame(
          reports = character(0),
          created_by = character(0),
          locked_by = character(0),
          last_rebuild = character(0),
          size = character(0),
          stringsAsFactors = FALSE
        )
      } else {
        lockfiles <- vapply(reports, function(x) {
          lock <- private$read_lock(x)
          if (is.null(lock) || is.na(lock$user)) NA_character_ else lock$user
        }, FUN.VALUE = character(1), USE.NAMES = FALSE)

        created_by <- vapply(reports, function(x) {
          creator_file <- file.path(self$get_abs_report_path(x), ".creator.rds")
          if (file.exists(creator_file)) {
            val <- readRDS(creator_file)
            if (is.null(val)) NA_character_ else as.character(val)
          } else {
            NA_character_
          }
        }, FUN.VALUE = character(1), USE.NAMES = FALSE)

        last_rebuild <- vapply(reports, function(x) {
          rebuild_file <- file.path(self$get_abs_report_path(x), ".rebuild_time.rds")
          if (file.exists(rebuild_file)) {
            timestamp <- readRDS(rebuild_file)
            format(timestamp, "%Y-%m-%d %H:%M:%S")
          } else {
            "Never"
          }
        }, FUN.VALUE = character(1), USE.NAMES = FALSE)

        size_bytes <- vapply(reports, function(x) {
          self$get_report_size_bytes(x)
        }, FUN.VALUE = numeric(1), USE.NAMES = FALSE)

        size_label <- vapply(size_bytes, function(b) {
          if (b == 0) {
            "\u2014"
          } else if (b < 1024^2) {
            sprintf("%.0f KB", b / 1024)
          } else {
            sprintf("%.1f MB", b / 1024^2)
          }
        }, FUN.VALUE = character(1), USE.NAMES = FALSE)

        reports_df <- data.frame(
          reports = reports,
          created_by = created_by,
          locked_by = lockfiles,
          last_rebuild = last_rebuild,
          size = size_label,
          stringsAsFactors = FALSE
        )
      }

      self$available_reports(reports_df)

      reports_df
    },

    #' Method for storing loaded report title inside object.
    #' This assigns a value in `current_report_title` field
    #'
    #' @param title_or_index (character/numeric) Title of report or an index from objects' `available_reports`
    set_current_report_title = function(title_or_index) {
      if (is.character(title_or_index)) {
        self$current_report_title(title_or_index)
      } else {
        self$current_report_title(self$available_reports()[title_or_index])
      }
    },

    #' Get absolute report path
    #'
    #' @param title (character) A title of report to get path of
    #'
    #' @return (character) A path of desired report
    get_abs_report_path = function(title) {
      paste0(self$reports_path, "/", title)
    },

    #' Save report with provided title
    #' This utilizes methods from `teal.reporter::Reporter` to store files required to load and save reports
    #' If a report with specific title exists, it will overwrite it.
    #' @param report_title (`character`) A title for the saved report.
    #' @param reporter (`Reporter`) A reporter object passed from `teal::init`
    #' @param first (`logical`) Whether this is the first time saving the report.
    #'
    save_report_files = function(report_title, reporter, first = FALSE) {
      if (!dir.exists(self$get_abs_report_path(report_title))) {
        dir.create(self$get_abs_report_path(report_title))
      }

      # Store creator information if not already saved
      private$save_creator(report_title)

      if (!self$is_locked_by_other(report_title)) {
        # Only save to JSON if there are cards
        if (length(reporter$get_cards()) > 0) {
          path <- self$get_abs_report_path(report_title)
          tryCatch(
            {
              # Only files present before this write may be cleaned up, so card files written
              # meanwhile by another session (e.g. a rebuild) are never deleted.
              previous_card_files <- private$list_card_files(path)
              reporter$set_id(report_title)
              reporter$to_jsondir(path)
              private$cleanup_orphaned_rds(path, previous_card_files)
              private$save_card_codes(reporter, path)
            },
            error = function(e) {
              showNotification(e$message, type = "error")
            }
          )
        }

        # Always update lock and current title
        self$current_report_title(report_title)
        if (!is.null(self$my_locked_report)) private$unlock_report(self$my_locked_report)
        private$lock_report(report_title)
        self$available_reports(self$list_reports())
      }
      NULL
    },

    #' Load report to report previewer
    #' This utilizes methods from `teal.reporter::Reporter` to load reports
    #'
    #' @param selected_title (`integer` or `character`) An index or a title of a report to load
    #' @param reporter (`Reporter`) A reporter object passed from `teal::init`
    #' @param skip_lock (`boolean`) Whether to skip locking a report or not
    load_report = function(selected_title, reporter, skip_lock = FALSE) {
      assertthat::assert_that(
        is.character(selected_title) | is.numeric(selected_title)
      )
      report_title <- ifelse(
        is.numeric(selected_title), self$available_reports()[selected_title, ][[1]], selected_title
      )
      report_dir <- self$get_abs_report_path(report_title)

      tryCatch(
        {
          private$read_report_dir(reporter, report_dir)
          # Remember what was just loaded so that the auto-save observer, which runs on a later
          # reactive flush, can skip re-saving content that is already on disk.
          private$.loaded_cards <- shiny::isolate(reporter$get_cards())

          # Only update state if loading succeeded
          if (!skip_lock) {
            if (!is.null(self$my_locked_report)) private$unlock_report(self$my_locked_report)
            if (!self$is_locked_by_other(report_title, message_type = "warning")) {
              private$lock_report(report_title)
              self$read_only_mode(FALSE)
            } else {
              self$read_only_mode(TRUE)
            }
          } else {
            self$read_only_mode(TRUE)
          }
          self$current_report_title(report_title)
          # Refresh the list so the report table shows the lock just taken
          self$list_reports()
        },
        error = function(e) {
          showNotification(e$message, type = "error")
        }
      )
    },

    #' Merge reports together
    #'
    #' @param x_title Base report title
    #' @param y_title Title of report to merge into x
    #' @param reporter A `TealReporter` object
    merge_reports = function(x_title, y_title, reporter) {
      y_rep <- teal.reporter::Reporter$new()

      x_dir <- self$get_abs_report_path(x_title)
      y_dir <- self$get_abs_report_path(y_title)

      # Check if Report.json exists for both reports
      if (!file.exists(file.path(x_dir, "Report.json"))) {
        stop(paste("Report", x_title, "has no saved content to merge"))
      }
      if (!file.exists(file.path(y_dir, "Report.json"))) {
        stop(paste("Report", y_title, "has no saved content to merge"))
      }

      self$load_report(x_title, x_rep, skip_lock = TRUE)
      self$load_report(y_title, y_rep, skip_lock = TRUE)

      reporter$append_cards(y_rep$get_cards())

      self$save_report_files(x_title, reporter)
    },

    #' Reset report manager
    #'
    #' @return the return of `self$list_reports()`
    reset = function() {
      if (!is.null(self$current_report_title()) && !is.null(self$my_locked_report)) {
        private$unlock_report(self$my_locked_report)
      }
      self$current_report_title(NULL)
      self$read_only_mode(FALSE)
      self$list_reports()
    },

    #' Delete report
    #' @param selected_title (integer or character) An index or a title of a report to load
    delete_report = function(selected_title) {
      assertthat::assert_that(
        is.character(selected_title) | is.numeric(selected_title)
      )

      if (is.numeric(selected_title)) {
        avail_reports <- self$available_reports()
        if (nrow(avail_reports) >= selected_title) {
          report_title <- as.character(avail_reports$reports[selected_title])
        } else {
          showNotification("Selected report index is out of range.", type = "error")
          return()
        }
      } else {
        report_title <- selected_title
      }

      # Validate report title
      if (is.null(report_title) || length(report_title) == 0 || !nzchar(report_title)) {
        showNotification("Invalid report title.", type = "error")
        return()
      }

      report_dir <- self$get_abs_report_path(report_title)

      if (!self$is_locked_by_other(report_title, verbose = FALSE)) {
        success <- tryCatch(
          {
            unlink(report_dir, recursive = TRUE)
            TRUE
          },
          error = function(e) {
            showNotification(paste("Error deleting report:", e$message), type = "error")
            FALSE
          }
        )

        if (success) {
          if (identical(self$current_report_title(), report_title)) {
            self$reset()
          }
          showNotification(paste("Successfully deleted report:", report_title), type = "message")
        }
      } else {
        showNotification(paste("Cannot delete locked report:", report_title), type = "error")
      }

      self$list_reports()
    },

    #' Checks if report is locked by another user
    #' @param report_title (character) A title for the saved report.
    #' @param verbose (boolean) Whether to show notification on locked report or not
    #' @param message_type (character) `shiny::showNotification's` type argument
    #'
    #' @return logical(1) TRUE if locked by another user or session, FALSE if unlocked or locked by this session
    is_locked_by_other = function(report_title, verbose = TRUE, message_type = "error") {
      status <- self$lock_status(report_title)
      if (status %in% c("none", "mine")) {
        return(FALSE)
      }
      if (verbose) {
        msg <- if (status == "same_user") {
          paste(
            "This report is locked by you in another session.",
            "Release that lock from the report list to edit it here."
          )
        } else {
          paste(
            "This report is locked by:", private$read_lock(report_title)$user,
            "Cannot save or delete report until unlocked."
          )
        }
        showNotification(msg, type = message_type)
      }
      TRUE
    },

    #' Get the lock status of a report from the point of view of this session
    #' @description
    #' Lock ownership is decided by a per-session token stored in the lock file, so two
    #' sessions of the same user (or of different users sharing a fallback user name)
    #' do not share a lock. Lock files written by older versions only hold a user name;
    #' those count as this session's lock only if this session recorded taking it.
    #' This method does not change any state.
    #' @param report_title (`character`) Title of the report.
    #' @return `character(1)`: `"none"` if the report is not locked, `"mine"` if this session
    #' holds the lock, `"same_user"` if another session of the current user holds it
    #' (for example a crashed or still open tab), `"other"` otherwise. Without an authenticated
    #' user name, locks of other sessions are always `"other"`.
    lock_status = function(report_title) {
      lock <- private$read_lock(report_title)
      if (is.null(lock)) {
        return("none")
      }
      is_mine <- if (!is.na(lock$token)) {
        identical(lock$token, private$.lock_token)
      } else {
        identical(self$my_locked_report, report_title)
      }
      # Without an authenticated user everyone shares the fallback name, so a matching name
      # says nothing about who holds the lock.
      if (is_mine) {
        "mine"
      } else if (!private$is_fallback_user() && identical(lock$user, private$get_user_name())) {
        "same_user"
      } else {
        "other"
      }
    },

    #' Rename report
    #' @param old_title (character) Current report title
    #' @param new_title (character) New report title
    #' @param reporter (Reporter) A reporter object
    rename_report = function(old_title, new_title, reporter) {
      old_path <- self$get_abs_report_path(old_title)
      new_path <- self$get_abs_report_path(new_title)

      if (!dir.exists(old_path)) {
        stop("Report directory does not exist")
      }

      if (dir.exists(new_path)) {
        stop("A report with that name already exists")
      }

      # Rename directory
      file.rename(old_path, new_path)

      # Update current title if this is the active report
      if (identical(self$current_report_title(), old_title)) {
        self$current_report_title(new_title)
        # Update reporter ID
        reporter$set_id(new_title)
        # Save updated ID to JSON
        reporter$to_jsondir(new_path)
      }

      self$list_reports()
    },

    #' Check if this would be a new report
    #' @param reporter (Reporter) A reporter object
    #' @return logical indicating if this is a new report
    is_new_report = function(reporter) {
      current_title <- self$current_report_title()
      has_cards <- length(reporter$get_cards()) > 0
      is.null(current_title) && has_cards
    },

    #' Create new report with title
    #' @param report_title (character) Title for the new report
    #' @param reporter (Reporter) A reporter object
    create_new_report = function(report_title, reporter) {
      if (is.null(report_title) || !nzchar(report_title)) {
        stop("Report title cannot be empty")
      }

      # Set the current report title and full access mode
      self$current_report_title(report_title)
      self$read_only_mode(FALSE)

      # Create report directory if it doesn't exist
      if (!dir.exists(self$get_abs_report_path(report_title))) {
        dir.create(self$get_abs_report_path(report_title), recursive = TRUE)
      }

      # Store creator information
      private$save_creator(report_title)

      # Save the report if it has cards
      if (length(reporter$get_cards()) > 0) {
        self$save_report_files(report_title, reporter)
      } else {
        # Even without cards, lock the report for the user
        if (!is.null(self$my_locked_report)) private$unlock_report(self$my_locked_report)
        private$lock_report(report_title)
        self$available_reports(self$list_reports())
      }
    },

    #' Add `observeEvent` to invoke auto save on reporter cards change.
    #'
    #' @param reporter (Reporter) A reporter object passed from `teal::init`
    auto_save_observer = function(reporter) {
      shiny::observeEvent(reporter$get_cards(),
        {
          cards <- reporter$get_cards()
          cards_count <- length(cards)
          current_title <- self$current_report_title()
          is_read_only <- self$read_only_mode()

          # The first change after a load is the load itself: its content is already on disk.
          just_loaded <- !is.null(private$.loaded_cards) && identical(cards, private$.loaded_cards)
          private$.loaded_cards <- NULL

          # If no current title but cards exist, trigger new report modal
          if (is.null(current_title) && cards_count > 0) {
            # Set a flag that a new report modal should be shown
            if (!is.null(self$session)) {
              self$session$sendCustomMessage("show_new_report_modal", list())
            }
            return()
          }

          # Reset if no cards
          if (!is.null(current_title) && cards_count == 0) {
            self$reset()
          }

          # This session believes it can edit, but its lock was released or taken over
          # (e.g. from another tab): stop editing instead of silently skipping saves.
          if (!is.null(current_title) && cards_count > 0 && !is_read_only &&
            self$lock_status(current_title) != "mine") {
            if (identical(self$my_locked_report, current_title)) self$my_locked_report <- NULL
            self$read_only_mode(TRUE)
            showNotification(
              paste(
                "You no longer hold the lock on this report, so changes cannot be saved.",
                "The report is now read-only. Load it again to edit."
              ),
              type = "warning"
            )
            return()
          }

          # Auto-save only if report already exists, not in read-only mode, and not locked by others
          if (!is.null(current_title) && cards_count > 0 && !is_read_only &&
            !just_loaded &&
            !self$is_locked_by_other(current_title, verbose = FALSE)) {
            # Guard against external uploads overwriting the active report:
            # If the reporter's ID no longer matches the current report title,
            # it means the reporter was loaded externally (e.g. via teal.reporter upload).
            # Reset the ReportManager to prevent saving uploaded content over the active report.
            reporter_id <- reporter$get_id()
            if (!identical(reporter_id, current_title)) {
              self$reset()
              return()
            }
            print("Report updated. Saving changes.")
            withProgress(message = "Saving report...", value = 0.3, {
              self$save_report_files(current_title, reporter)
              incProgress(0.7)
            })
          } else if (!is.null(current_title) && cards_count > 0 && is_read_only) {
            # Show warning if trying to modify read-only report
            showNotification("This report is in read-only mode. Changes cannot be saved.", type = "warning")
          }
        },
        ignoreInit = TRUE
      )
    },

    #' Unlock a locked report
    #' @param report_title (character) Title of the report to unlock
    unlock_report_public = function(report_title) {
      if (self$is_locked_by_other(report_title, verbose = FALSE)) {
        private$unlock_report(report_title, force = TRUE)
        self$list_reports()
        showNotification(paste("Unlocked report:", report_title), type = "message")
      } else {
        showNotification(paste("Report is not locked:", report_title), type = "warning")
      }
    },

    #' Release lock on current report (keep report loaded but make it read-only)
    #' @param report_title (character) Title of the report to release lock from
    release_lock = function(report_title = NULL) {
      if (is.null(report_title)) {
        report_title <- self$current_report_title()
      }

      # The current user may release a lock held by this session, or one of their own locks
      # left by another session (another tab, or a session that ended without cleanup).
      if (!is.null(report_title) && self$lock_status(report_title) %in% c("mine", "same_user")) {
        private$unlock_report(report_title, force = TRUE)
        if (identical(self$current_report_title(), report_title)) self$read_only_mode(TRUE)
        self$list_reports()
        showNotification(paste("Released lock on report:", report_title, "(now read-only)"), type = "message")
      } else {
        showNotification("No locked report to release", type = "warning")
      }
    },

    #' Set up CSV download observer
    #' @description
    #' Registers the `observeEvent` that handles CSV download clicks.
    #' Call once from `moduleServer` after initialization.
    #' @param input Shiny input object from `moduleServer`
    setup_csv_download = function(input) {
      shiny::observeEvent(input$csv_download_click, {
        report_name <- input$csv_download_click
        tmp_dir <- file.path(tempdir(), paste0("csv_export_", gsub("[^[:alnum:]]", "_", report_name)))
        written <- tryCatch(
          self$export_tables_to_csv(report_name, tmp_dir),
          error = function(e) {
            shiny::showNotification(
              sprintf("Error exporting tables: %s", conditionMessage(e)),
              type = "error"
            )
            character(0)
          }
        )
        if (length(written) == 0) {
          shiny::showNotification("No tables found in this report.", type = "warning")
          return()
        }
        safe_title <- gsub("[^[:alnum:]_-]", "_", report_name)
        if (length(written) == 1L) {
          raw_bytes <- readBin(written[[1]], what = "raw", n = file.size(written[[1]]))
          self$session$sendCustomMessage("trigger_csv_download", list(
            b64 = jsonlite::base64_enc(raw_bytes),
            filename = paste0(safe_title, "_tables.csv"),
            type = "text/csv"
          ))
        } else {
          zip_path <- file.path(tmp_dir, paste0(safe_title, "_tables.zip"))
          zip::zip(zipfile = zip_path, files = written, mode = "cherry-pick")
          raw_bytes <- readBin(zip_path, what = "raw", n = file.size(zip_path))
          self$session$sendCustomMessage("trigger_csv_download", list(
            b64 = jsonlite::base64_enc(raw_bytes),
            filename = paste0(safe_title, "_tables.zip"),
            type = "application/zip"
          ))
        }
      })
    },

    #' Export all tables from a saved report as CSV files
    #' @description
    #' Loads the report from disk, extracts all table-type content from each card,
    #' converts each to a `data.frame` and writes it as a CSV file in `output_dir`.
    #' Returns the vector of written file paths, or an empty character vector when
    #' no tables are found.
    #' @param report_title (character) Title of the report to export.
    #' @param output_dir (character) Directory where CSV files will be written.
    #' @return character vector of written file paths.
    export_tables_to_csv = function(report_title, output_dir) {
      report_dir <- self$get_abs_report_path(report_title)
      if (!file.exists(file.path(report_dir, "Report.json"))) {
        return(character(0))
      }

      reporter <- teal.reporter::Reporter$new()
      private$read_report_dir(reporter, report_dir)

      tables <- private$extract_tables_from_reporter(reporter)
      if (length(tables) == 0) {
        return(character(0))
      }

      if (!dir.exists(output_dir)) dir.create(output_dir, recursive = TRUE)

      written <- character(length(tables))
      for (i in seq_along(tables)) {
        file_path <- file.path(output_dir, paste0(names(tables)[[i]], ".csv"))
        utils::write.table(tables[[i]], file = file_path, sep = ",", col.names = FALSE, row.names = FALSE)
        written[[i]] <- file_path
      }
      written
    },

    #' Get the on-disk size of a report's current card files in bytes
    #' @description
    #' Sums the file sizes of only the `.rds` files currently referenced by
    #' `Report.json`. Orphaned files from previous saves are excluded.
    #' Returns `0` when the report has no saved content.
    #' @param report_title (`character`) Title of the report.
    #' @return `numeric(1)` total size in bytes.
    get_report_size_bytes = function(report_title) {
      report_dir <- self$get_abs_report_path(report_title)
      json_path <- file.path(report_dir, "Report.json")
      if (!file.exists(json_path)) {
        return(0)
      }
      referenced <- private$referenced_card_files(json_path)
      if (length(referenced) == 0) {
        return(0)
      }
      sizes <- file.size(file.path(report_dir, referenced))
      sum(sizes, na.rm = TRUE)
    },

    #' Re-build reports
    #' @description
    #' Rebuild reports to include data that has changed.
    #' This will replace loaded report cards with new cards, that were rebuilt from
    #' a code used to generate these cards.
    #' @param report_title (character) A title for the saved report.
    #' @param rp (Reporter) A reporter object passed from `teal::init`
    rebuild_report = function(report_title, rp) {
      reporter <- teal.reporter::Reporter$new()
      report_dir <- self$get_abs_report_path(report_title)
      private$read_report_dir(reporter, report_dir)

      cards <- reporter$get_cards()
      code_file <- file.path(report_dir, "code.rds")
      card_codes <- if (file.exists(code_file)) readRDS(code_file) else list()

      for (i in seq_along(cards)) {
        card_name <- names(cards)[[i]]
        card <- cards[[i]]
        card_code <- if (i <= length(card_codes)) card_codes[[i]] else card[[length(card)]]

        # Remove teal's internal data-setup lines that can't be re-evaluated
        code_lines <- strsplit(card_code, "\n")[[1]]
        cleaned_lines <- code_lines[
          !grepl("^\\s*(stopifnot|lockEnvironment)\\(", code_lines) &
            !grepl("#\\s*@linksto\\b", code_lines) &
            !grepl("\\.raw_data", code_lines) &
            !grepl("\\[\\]", code_lines)
        ]
        cleaned <- paste(cleaned_lines, collapse = "\n")

        output <- tryCatch(
          eval(parse(text = cleaned)),
          error = function(e) {
            warning(sprintf("Failed to rebuild card '%s': %s", card_name, e$message))
            NULL
          }
        )

        if (!is.null(output)) {
          idx <- which(
            vapply(card, function(x) inherits(x, c("TableTree", "recordedplot", "chunk_output")), logical(1))
          )
          if (length(idx) > 0) {
            card[[idx[1]]] <- output
            reporter$replace_card(card = teal.reporter::teal_card(card), card_id = card_name)
            reporter$to_jsondir(report_dir)
          }
        }
      }

      # Save rebuild timestamp
      saveRDS(Sys.time(), private$get_metadata_path(report_title, ".rebuild_time.rds"))

      # Reload rebuilt report if it's the same as the one loaded.
      if (!is.null(self$current_report_title()) && report_title == self$current_report_title()) {
        self$load_report(report_title, rp)
        print("Current report loaded")
      }
      print(paste0(report_title, ": Rebuild done"))
      self$list_reports()
    }
  ),
  private = list(
    #' Cards as they were right after the last `load_report()`, or `NULL`.
    #' Lets the auto-save observer skip the save that the load itself triggers.
    .loaded_cards = NULL,

    #' Token identifying this session in lock files.
    .lock_token = NULL,

    #' Read a report's lock file
    #' @return `NULL` if the report is not locked or the lock file is unreadable, otherwise a
    #' list with `user` and `token`
    #' (`token` is `NA` for lock files written by older versions, which stored only the user name).
    read_lock = function(report_title) {
      lockfile_path <- private$get_metadata_path(report_title, ".lockfile.rds")
      if (!file.exists(lockfile_path)) {
        return(NULL)
      }
      val <- tryCatch(readRDS(lockfile_path), error = function(e) NULL)
      as_string <- function(x) if (length(x) == 1 && !is.na(x)) as.character(x) else NA_character_
      lock <- if (is.list(val)) {
        list(user = as_string(val$user), token = as_string(val$token))
      } else {
        list(user = as_string(val), token = NA_character_)
      }
      # An empty or corrupt lock file (e.g. a crash while writing it) identifies no one:
      # treat it as no lock, so the report can be used and the file overwritten.
      if (is.na(lock$user) && is.na(lock$token)) NULL else lock
    },

    #' Get current user name
    get_user_name = function() {
      if (private$is_fallback_user()) "Current User" else as.character(private$raw_user_name())
    },

    #' User name from the environment or Shiny session, possibly `NULL` or empty
    raw_user_name = function() {
      if (interactive()) Sys.getenv("USER") else self$session$user
    },

    #' Whether no real user name is available and the shared fallback name is used
    is_fallback_user = function() {
      user_name <- private$raw_user_name()
      length(user_name) != 1 || is.na(user_name) || user_name == ""
    },

    #' Get metadata file path
    get_metadata_path = function(report_title, filename) {
      file.path(self$get_abs_report_path(report_title), filename)
    },

    #' Lock report so that it can't be overwritten by another user
    lock_report = function(report_title) {
      if (!self$is_locked_by_other(report_title)) {
        self$my_locked_report <- report_title
        saveRDS(
          object = list(user = private$get_user_name(), token = private$.lock_token),
          file = private$get_metadata_path(report_title, ".lockfile.rds")
        )
      }
    },

    #' Unlock report
    #' Removes the lock file only if this session holds the lock, or if `force` is `TRUE`
    #' (an explicit unlock or release requested by the user).
    unlock_report = function(report_title, force = FALSE) {
      if (is.null(report_title)) {
        return(invisible(NULL))
      }
      lockfile_path <- private$get_metadata_path(report_title, ".lockfile.rds")
      if (file.exists(lockfile_path) && (force || self$lock_status(report_title) == "mine")) {
        file.remove(lockfile_path)
      }
      if (identical(self$my_locked_report, report_title)) {
        self$my_locked_report <- NULL
      }
      invisible(NULL)
    },

    #' Save creator information
    save_creator = function(report_title) {
      creator_file <- private$get_metadata_path(report_title, ".creator.rds")
      if (!file.exists(creator_file)) {
        saveRDS(object = private$get_user_name(), file = creator_file)
      }
    },

    #' Names of the `teal.reporter` card files (`file<hex>.rds`) in a report directory
    list_card_files = function(path) {
      list.files(path, pattern = "^file[0-9a-f]+\\.rds$", full.names = FALSE)
    },

    #' Read a saved report from `report_dir` into `reporter`
    #' Reads once more on failure: another session saving the same report may have just
    #' deleted the card files that the `Report.json` read first still pointed to.
    read_report_dir = function(reporter, report_dir) {
      read_once <- function() {
        report_id <- jsonlite::read_json(file.path(report_dir, "Report.json"))$id
        reporter$set_id(as.character(report_id))
        reporter$from_jsondir(report_dir)
      }
      tryCatch(read_once(), error = function(e) read_once())
      invisible(reporter)
    },

    #' Card file names referenced by a `Report.json`
    #' @return `character` of file names, or `NULL` if the file cannot be read or any card
    #' entry lacks a valid `path` (e.g. reports saved in an older format).
    referenced_card_files = function(json_path) {
      if (!file.exists(json_path)) {
        return(NULL)
      }
      report_json <- tryCatch(jsonlite::read_json(json_path), error = function(e) NULL)
      if (is.null(report_json)) {
        return(NULL)
      }
      paths <- lapply(report_json$cards, function(card) if (is.list(card)) card$path else NULL)
      is_valid <- vapply(paths, function(x) is.character(x) && length(x) == 1 && nzchar(x), logical(1))
      if (!all(is_valid)) {
        return(NULL)
      }
      as.character(unlist(paths, use.names = FALSE))
    },

    #' Remove card files in `path` left over from previous saves
    #' @description
    #' `teal.reporter` writes each card to a new `tempfile()`-named file (`file<hex>.rds`) on every
    #' save. Only files with that name pattern that the current `Report.json` does not reference are
    #' removed, and only among `candidates`; any other file is kept. Nothing is removed if
    #' `Report.json` cannot be parsed.
    cleanup_orphaned_rds = function(path, candidates = private$list_card_files(path)) {
      referenced <- private$referenced_card_files(file.path(path, "Report.json"))
      if (is.null(referenced)) {
        return(invisible(NULL))
      }
      orphans <- setdiff(intersect(candidates, private$list_card_files(path)), referenced)
      if (length(orphans) > 0) file.remove(file.path(path, orphans))
      invisible(NULL)
    },

    #' Save code from each card as `code.rds` in the report directory.
    save_card_codes = function(reporter, path) {
      cards <- reporter$get_cards()
      code_list <- lapply(cards, function(card) {
        idx <- which(vapply(card, function(x) inherits(x, "code_chunk"), logical(1)))
        if (length(idx) > 0) paste(vapply(card[idx], as.character, character(1)), collapse = "\n") else NA_character_
      })
      saveRDS(unname(code_list), file.path(path, "code.rds"))
    },

    #' Extract all table-type content from a Reporter as a named list of data.frames
    extract_tables_from_reporter = function(reporter) {
      cards <- reporter$get_cards()
      result <- list()
      for (card_i in seq_along(cards)) {
        card <- cards[[card_i]]
        card_name <- names(cards)[[card_i]]
        card_title <- tryCatch(
          teal.reporter::metadata(card)$title,
          error = function(e) NULL
        )
        if (is.null(card_title) || !nzchar(card_title)) card_title <- card_name
        if (is.null(card_title) || !nzchar(card_title)) card_title <- paste0("card_", card_i)
        safe_title <- gsub("[^[:alnum:]_-]", "_", card_title)

        # Collect content elements: ReportCard R6 uses $get_content(), teal_card S3 is a plain list
        elements <- if (inherits(card, "ReportCard")) card$get_content() else as.list(card)

        tbl_count <- 0L
        for (elem in elements) {
          # Unwrap TableBlock (used by ReportCard$append_table)
          if (inherits(elem, "TableBlock")) {
            elem <- tryCatch(elem$get_content(), error = function(e) NULL)
          }
          df <- NULL
          if (inherits(elem, c("TableTree", "ElementaryTable"))) {
            df <- tryCatch(
              {
                as.data.frame(
                  rtables::matrix_form(elem)$strings,
                  stringsAsFactors = FALSE
                )
              },
              error = function(e) NULL
            )
          } else if (inherits(elem, "chunk_output")) {
            df <- tryCatch(as.data.frame(elem[[1]]), error = function(e) NULL)
          } else if (inherits(elem, "listing_df") || is.data.frame(elem)) {
            df <- as.data.frame(elem)
          }
          if (!is.null(df)) {
            tbl_count <- tbl_count + 1L
            key <- if (tbl_count == 1L) safe_title else paste0(safe_title, "_", tbl_count)
            # Deduplicate key across all cards using a numeric suffix
            if (key %in% names(result)) {
              n <- 2L
              while (paste0(key, "_", n) %in% names(result)) n <- n + 1L
              key <- paste0(key, "_", n)
            }
            result[[key]] <- df
          }
        }
      }
      result
    },

    #' Register `onSessionEnded` to unlock report when session is closed
    register_cleanup = function() {
      if (!is.null(self$session)) {
        self$session$onSessionEnded(function() {
          private$unlock_report(self$my_locked_report)
        })
      }
    }
  )
)
