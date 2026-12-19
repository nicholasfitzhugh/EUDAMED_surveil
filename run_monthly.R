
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
  
  date_tag <- format(run_date, "%Y%m%d")
  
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
  
  source("R/01_download.R")
  source("R/02_process.R")
  source("R/03_compare.R")
  source("R/04_report.R")
  
  message("All modules loaded.")
  
  
  # ----------------------------------------
  # 3D. DEFINE FILE LOCATIONS
  # ----------------------------------------
  
  raw_file <- file.path(
    paths$raw,
    paste0("eudamed_udi_", date_tag, ".gz")
  )
  
  snapshot_file <- file.path(
    paths$snapshots,
    paste0("class3_snapshot_", date_tag, ".rds")
  )
  
  
  # ----------------------------------------
  # 4. BACK UP HISTORICAL DATABASE
  # ----------------------------------------
  
  # Module 03 updates history before Module 04
  # generates the report.
  #
  # We therefore back up the history so that
  # a failed report can be rolled back safely.
  
  history_files <- file.path(
    paths$historical,
    c(
      "basic_udi_history.rds",
      "udi_di_history.rds"
    )
  )
  
  history_existed <- file.exists(history_files)
  
  backup_dir <- tempfile(
    pattern = "history_backup_",
    tmpdir = paths$logs
  )
  
  dir.create(
    backup_dir,
    recursive = TRUE
  )
  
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
  
  comparison_started <- FALSE
  history_committed <- FALSE
  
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
  
  # Roll back history if a later stage fails.
  on.exit({
    
    if (
      comparison_started &&
      !history_committed
    ) {
      restore_history()
    }
    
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
    output_file = snapshot_file,
    pagesize = extraction_settings$pagesize,
    emdn_file = emdn_reference_file,
    emdn_release_label = "2026"
  )
  
  
  # ----------------------------------------
  # 7. COMPARE WITH HISTORICAL DATABASE
  # ----------------------------------------
  
  message("")
  message("MODULE 03: COMPARE")
  
  comparison_started <- TRUE
  
  comparison <- compare_eudamed(
    snapshot_file = snapshot_file,
    history_dir = paths$historical,
    output_dir = paths$output,
    run_date = run_date
  )
  
  
  # ----------------------------------------
  # 8. GENERATE EXCEL REPORT
  # ----------------------------------------
  
  message("")
  message("MODULE 04: REPORT")
  
  report_file <- create_eudamed_report(
    comparison = comparison,
    output_dir = paths$output,
    run_date = run_date
  )
  
  
  # ----------------------------------------
  # 9. COMMIT HISTORICAL DATABASE
  # ----------------------------------------
  
  # The comparison and report have both
  # completed successfully.
  
  history_committed <- TRUE
  
  message("Historical database successfully updated.")
  
  
  # ----------------------------------------
  # 10. OPTIONAL RAW FILE CLEANUP
  # ----------------------------------------
  
  if (!download_settings$keep_raw_files) {
    
    if (file.exists(raw_file)) {
      
      unlink(raw_file)
      
      message("Raw download removed.")
    }
  }
  
  
  # ----------------------------------------
  # 11. EXECUTION SUMMARY
  # ----------------------------------------
  
  message("")
  message("--------------------------------------")
  message("EUDAMED MONITORING COMPLETED")
  message("--------------------------------------")
  
  message("Snapshot: ", snapshot_file)
  message("Excel report: ", report_file)
  message("Log file: ", log_file)
  
  print(comparison$summary)
  
  return(
    invisible(
      list(
        comparison = comparison,
        report_file = report_file,
        snapshot_file = snapshot_file,
        log_file = log_file
      )
    )
  )
}


# ------------------------------------------
# 4. EXECUTE
# ------------------------------------------

run_result <- run_monthly()
