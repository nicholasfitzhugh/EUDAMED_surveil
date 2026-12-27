
# ==========================================
# EUDAMED MONITORING
# MAIN EXECUTION SCRIPT
# ==========================================


# ------------------------------------------
# 1. IDENTIFY PROJECT DIRECTORY
# ------------------------------------------

# When executed through Rscript, identify
# the directory containing this script.

script_argument <- grep(
  "^--file=",
  commandArgs(trailingOnly = FALSE),
  value = TRUE
)

if (length(script_argument) > 0) {
  
  script_path <- sub(
    "^--file=",
    "",
    script_argument[1]
  )
  
  project_dir <- dirname(
    normalizePath(
      script_path,
      winslash = "/"
    )
  )
  
} else {
  
  # When executed from RStudio:
  # make sure the project is the working directory.
  
  project_dir <- normalizePath(
    getwd(),
    winslash = "/"
  )
}

setwd(project_dir)


# ------------------------------------------
# 2. LOAD CONFIGURATION
# ------------------------------------------

source("config.R")


# ------------------------------------------
# 3. DEFINE MAIN FUNCTION
# ------------------------------------------

run_monthly <- function() {
  
  run_date <- Sys.Date()
  
  timestamp <- format(
    Sys.time(),
    "%Y%m%d_%H%M%S"
  )
  
  
  # ----------------------------------------
  # 3A. SET UP LOGGING
  # ----------------------------------------
  
  log_file <- file.path(
    paths$logs,
    
    
    
    paste0("run_", timestamp, ".log")
  )
  
  log_connection <- file(
    log_file,
    open = "wt",
    encoding = "UTF-8"
  )
  
  sink(
    log_connection,
    split = TRUE
  )
  
  sink(
    log_connection,
    type = "message"
  )
  
  on.exit({
    
    sink(type = "message")
    sink()
    close(log_connection)
    
  }, add = TRUE)
  
  
  message("--------------------------------------")
  message("EUDAMED MONITORING STARTED")
  message("Execution date: ", run_date)
  message("Project directory: ", project_dir)
  message("--------------------------------------")
  
  
  # ----------------------------------------
  # 3B. CHECK REQUIRED PACKAGES
  # ----------------------------------------
  
  required_packages <- c(
    "httr2",
    "jsonlite",
    "dplyr",
    "openxlsx"
  )
  
  missing_packages <- required_packages[
    !vapply(
      required_packages,
      requireNamespace,
      logical(1),
      quietly = TRUE
    )
  ]
  
  if (length(missing_packages) > 0) {
    
    stop(
      "Missing R packages: ",
      paste(missing_packages, collapse = ", ")
    )
  }
  
  
  # ----------------------------------------
  # 3C. LOAD MODULES
  # ----------------------------------------

  source("R/00_file_management.R")
  source("R/01_download.R")
  source("R/02_process.R")
  source("R/03_compare.R")
  source("R/04_report.R")
  
  message("All modules loaded.")
  
  
  
  # ----------------------------------------
  # 3D. DEFINE FILE LOCATIONS
  # ----------------------------------------
  
  run_tag <- format(Sys.time(), "%Y%m%d_%H%M%S")
  
  date_tag <- format(run_date, "%Y%m%d")
  
  month_tag <- format(run_date, "%Y_%m")
  
  
  # Raw EUDAMED download
  raw_file <- file.path(
    paths$raw,
    paste0("eudamed_udi_", date_tag, ".gz")
  )
  
  
  # Temporary files
  staged_snapshot_file <- file.path(
    paths$staging,
    paste0("class3_snapshot_", run_tag, ".rds")
  )
  
  staged_report_file <- file.path(
    paths$report_staging,
    paste0("EUDAMED_report_", run_tag, ".xlsx")
  )
  
  
  # Current snapshot
  current_snapshot_file <- file.path(
    paths$snapshot_current,
    "class3_snapshot_current.rds"
  )
  
  
  # Monthly snapshot archive
  monthly_snapshot_file <- file.path(
    paths$snapshot_archive,
    paste0("class3_snapshot_", month_tag, ".rds")
  )
  
  
  # Permanent baseline
  baseline_snapshot_file <- file.path(
    paths$snapshot_baseline,
    "class3_snapshot_baseline.rds"
  )
  
  
  # Current Excel report
  current_report_file <- file.path(
    paths$output,
    "EUDAMED_report.xlsx"
  )
  
  
  # ----------------------------------------
  # 4. BACK UP DATABASES AND PUBLISHED FILES
  # ----------------------------------------
  
  # Historical identifier databases
  history_files <- file.path(
    paths$historical,
    c(
      "basic_udi_history.rds",
      "udi_di_history.rds"
    )
  )
  
  history_existed <- file.exists(history_files)
  
  # Create backup directory
  backup_dir <- tempfile(
    pattern = "history_backup_",
    tmpdir = paths$logs
  )
  
  dir.create(
    backup_dir,
    recursive = TRUE
  )
  
  # Back up historical databases
  if (any(history_existed)) {
    
    backup_success <- file.copy(
      history_files[history_existed],
      backup_dir,
      overwrite = TRUE
    )
    
    if (!all(backup_success)) {
      stop("Could not back up historical database.")
    }
  }
  
  
  # ----------------------------------------
  # BACK UP PUBLISHED FILES
  # ----------------------------------------
  
  published_targets <- c(
    current_snapshot_file,
    monthly_snapshot_file,
    baseline_snapshot_file,
    current_report_file
  )
  
  published_existed <- file.exists(published_targets)
  
  published_backup_dir <- file.path(
    backup_dir,
    "published"
  )
  
  dir.create(
    published_backup_dir,
    recursive = TRUE
  )
  
  if (any(published_existed)) {
    
    backup_success <- file.copy(
      published_targets[published_existed],
      published_backup_dir,
      overwrite = TRUE
    )
    
    if (!all(backup_success)) {
      stop("Could not back up published files.")
    }
  }
  
  
  # ----------------------------------------
  # TRACK EXECUTION STATUS
  # ----------------------------------------
  
  comparison_started <- FALSE
  history_committed <- FALSE
  report_archive_file <- NULL
  
  
  # ----------------------------------------
  # RESTORE HISTORICAL DATABASES
  # ----------------------------------------
  
  restore_history <- function() {
    
    message("Restoring historical database...")
    
    for (i in seq_along(history_files)) {
      
      if (history_existed[i]) {
        
        backup_file <- file.path(
          backup_dir,
          basename(history_files[i])
        )
        
        file.copy(
          backup_file,
          history_files[i],
          overwrite = TRUE
        )
        
      } else {
        
        if (file.exists(history_files[i])) {
          unlink(history_files[i])
        }
      }
    }
  }
  
  
  # ----------------------------------------
  # ROLLBACK IF EXECUTION FAILS
  # ----------------------------------------
  
  on.exit({
    
    if (comparison_started && !history_committed) {
      
      message("Rolling back failed execution.")
      
      # Restore historical databases
      restore_history()
      
      # Restore previously published files
      for (i in seq_along(published_targets)) {
        
        target <- published_targets[i]
        
        if (published_existed[i]) {
          
          backup_file <- file.path(
            published_backup_dir,
            basename(target)
          )
          
          if (file.exists(backup_file)) {
            
            file.copy(
              backup_file,
              target,
              overwrite = TRUE
            )
            
          } else {
            
            warning(
              "Backup missing for: ",
              target
            )
          }
          
        } else {
          
          if (file.exists(target)) {
            unlink(target)
          }
        }
      }
      
      # Remove incomplete report archive
      if (
        !is.null(report_archive_file) &&
        file.exists(report_archive_file)
      ) {
        unlink(report_archive_file)
      }
    }
    
    # Remove temporary backup directory
    unlink(
      backup_dir,
      recursive = TRUE
    )
    
  }, add = TRUE)
  
  # ----------------------------------------
  # 5. DOWNLOAD EUDAMED
  # ----------------------------------------
  
  message("")
  message("MODULE 01: DOWNLOAD")
  
  raw_file <- download_eudamed(
    output_file = raw_file,
    force_download = download_settings$force_download,
    timeout_seconds = download_settings$timeout_seconds
  )
  
  
  # ----------------------------------------
  # 6. PROCESS EUDAMED
  # ----------------------------------------
  
  message("")
  message("MODULE 02: PROCESS")
  
  class3_snapshot <- process_eudamed(
    input_file = raw_file,
    output_file = staged_snapshot_file,
    pagesize = extraction_settings$pagesize,
    emdn_file = emdn_reference_file,
    emdn_release_label = emdn_release
  )
  
  # ----------------------------------------
  # 7. COMPARE WITH HISTORICAL DATABASE
  # ----------------------------------------
  
  message("")
  message("MODULE 03: COMPARE")
  
  comparison_started <- TRUE
  
  comparison <- compare_eudamed(
    snapshot_file = staged_snapshot_file,
    history_dir = paths$historical,
    output_dir = paths$staging,
    run_date = run_date
  )
  
  # ----------------------------------------
  # 8. VALIDATE GENERATED FILES
  # ----------------------------------------
  
  message("")
  message("VALIDATING OUTPUTS")
  
  report_file <- create_eudamed_report(
    comparison = comparison,
    output_dir = paths$report_staging,
    run_date = run_date,
    output_file = staged_report_file
  )
  
  validate_eudamed_report(staged_report_file)
  
  if (
    !file.exists(staged_snapshot_file) ||
    is.na(file.info(staged_snapshot_file)$size) ||
    file.info(staged_snapshot_file)$size <= 0
  ) {
    stop("Staged snapshot is missing or empty.")
  }
  
  snapshot_test <- readRDS(staged_snapshot_file)
  
  if (nrow(snapshot_test) == 0) {
    stop("Staged snapshot contains no records.")
  }
  
  rm(snapshot_test)
  
  message("Output validation passed.")
  
  
  # ----------------------------------------
  # 9. MIGRATE EXISTING FILES
  # ----------------------------------------
  
  message("")
  message("MIGRATING EXISTING FILES")
  
  # Preserve previous date-based snapshots
  migrate_legacy_snapshots(
    snapshot_root = paths$snapshots,
    archive_dir = paths$snapshot_archive,
    baseline_file = baseline_snapshot_file,
    fallback_snapshot = staged_snapshot_file
  )
  
  # Preserve previous date-based reports
  migrate_legacy_reports(
    output_dir = paths$output,
    archive_dir = paths$report_archive
  )
  
  
  # ----------------------------------------
  # 10. PUBLISH MONTHLY SNAPSHOT
  # ----------------------------------------
  
  message("")
  message("PUBLISHING SNAPSHOTS")
  
  # Update monthly archive
  publish_file_safely(
    source_file = staged_snapshot_file,
    destination_file = monthly_snapshot_file
  )
  
  # Update current snapshot
  publish_file_safely(
    source_file = staged_snapshot_file,
    destination_file = current_snapshot_file
  )
  
  # Verify published snapshots
  if (!file.exists(monthly_snapshot_file) ||
      !file.exists(current_snapshot_file)) {
    stop("Snapshot publishing failed.")
  }
  
  
  # ----------------------------------------
  # 11. ARCHIVE AND PUBLISH EXCEL REPORT
  # ----------------------------------------
  
  message("")
  message("PUBLISHING EXCEL REPORT")
  
  # If a current report exists, prepare archive path
  if (file.exists(current_report_file)) {
    
    report_archive_file <- make_unique_archive_path(
      directory = paths$report_archive,
      stem = "EUDAMED_report",
      timestamp = run_tag,
      extension = "xlsx"
    )
  }
  
  # Publish the new report and archive previous report
  publish_file_safely(
    source_file = staged_report_file,
    destination_file = current_report_file,
    archive_file = report_archive_file
  )
  
  # Validate the published report
  validate_eudamed_report(
    current_report_file
  )
  
  
  # ----------------------------------------
  # 12. COMMIT HISTORICAL DATABASE
  # ----------------------------------------
  
  # Only commit after successful report and
  # snapshot publication.
  
  history_committed <- TRUE
  
  message("Historical database successfully committed.")
  
  
  # ----------------------------------------
  # 13. APPLY RETENTION POLICIES
  # ----------------------------------------
  
  message("")
  message("APPLYING RETENTION POLICIES")
  
  # Keep 24 months of filtered snapshots
  tryCatch(
    prune_snapshot_archive(
      archive_dir = paths$snapshot_archive,
      run_date = run_date,
      retention_months =
        retention_settings$snapshot_months
    ),
    error = function(e) {
      warning(
        "Snapshot cleanup failed: ",
        e$message
      )
    }
  )
  
  # Keep only latest raw EUDAMED download
  if (isTRUE(retention_settings$keep_only_latest_raw)) {
    
    tryCatch(
      prune_raw_downloads(
        raw_dir = paths$raw,
        keep_file = raw_file
      ),
      error = function(e) {
        warning(
          "Raw file cleanup failed: ",
          e$message
        )
      }
    )
  }
  
  
  # ----------------------------------------
  # 14. CLEAN TEMPORARY FILES
  # ----------------------------------------
  
  # Remove staged snapshot and report
  unlink(staged_snapshot_file)
  unlink(staged_report_file)
  
  # Remove intermediate CSV exports created
  # by Module 03 for this execution.
  comparison_csvs <- list.files(
    paths$staging,
    pattern = paste0(
      "^(new_basic_udi|new_udi_di|updated_udi_di|comparison_summary)_",
      date_tag,
      "\\.csv$"
    ),
    full.names = TRUE
  )
  
  if (length(comparison_csvs) > 0) {
    unlink(comparison_csvs)
  }
  
  
  # ----------------------------------------
  # 15. EXECUTION SUMMARY
  # ----------------------------------------
  
  message("")
  message("--------------------------------------")
  message("EUDAMED MONITORING COMPLETED")
  message("--------------------------------------")
  
  message("Current report: ", current_report_file)
  message("Current snapshot: ", current_snapshot_file)
  message("Monthly snapshot: ", monthly_snapshot_file)
  message("Baseline snapshot: ", baseline_snapshot_file)
  message("Log file: ", log_file)
  
  print(comparison$summary)
  
  return(
    invisible(
      list(
        comparison = comparison,
        report_file = current_report_file,
        snapshot_file = current_snapshot_file,
        monthly_snapshot_file = monthly_snapshot_file,
        baseline_snapshot_file = baseline_snapshot_file,
        log_file = log_file
      )
    )
  )
}


# ------------------------------------------
# 4. EXECUTE
# ------------------------------------------

run_result <- run_monthly()
