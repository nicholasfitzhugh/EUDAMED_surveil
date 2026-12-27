
# ==========================================
# MODULE 00: FILE MANAGEMENT
# EUDAMED MONITORING
# ==========================================


# ------------------------------------------
# 1. CREATE UNIQUE ARCHIVE FILENAME
# ------------------------------------------

make_unique_archive_path <- function(
    directory,
    stem,
    timestamp,
    extension
) {
  
  dir.create(
    directory,
    recursive = TRUE,
    showWarnings = FALSE
  )
  
  candidate <- file.path(
    directory,
    paste0(
      stem, "_", timestamp, ".", extension
    )
  )
  
  counter <- 1L
  
  while (file.exists(candidate)) {
    
    candidate <- file.path(
      directory,
      paste0(
        stem, "_", timestamp, "_",
        counter, ".", extension
      )
    )
    
    counter <- counter + 1L
  }
  
  return(candidate)
}


# ------------------------------------------
# 2. VALIDATE EXCEL REPORT
# ------------------------------------------

validate_eudamed_report <- function(report_file) {
  
  if (!file.exists(report_file)) {
    stop("Report file does not exist: ", report_file)
  }
  
  if (
    is.na(file.info(report_file)$size) ||
    file.info(report_file)$size <= 0
  ) {
    stop("Report file is empty.")
  }
  
  required_sheets <- c(
    "Run_Summary",
    "New_Basic_UDI",
    "New_UDI_DI",
    "Version_Changes",
    "Methodology"
  )
  
  actual_sheets <- openxlsx::getSheetNames(
    report_file
  )
  
  missing_sheets <- setdiff(
    required_sheets,
    actual_sheets
  )
  
  if (length(missing_sheets) > 0) {
    
    stop(
      "Missing Excel worksheets: ",
      paste(missing_sheets, collapse = ", ")
    )
  }
  
  message("Excel report validation passed.")
  
  invisible(TRUE)
}


# ------------------------------------------
# 3. SAFELY PUBLISH A FILE
# ------------------------------------------

publish_file_safely <- function(
    source_file,
    destination_file,
    archive_file = NULL
) {
  
  if (!file.exists(source_file)) {
    stop("Source file does not exist: ", source_file)
  }
  
  destination_dir <- dirname(
    destination_file
  )
  
  dir.create(
    destination_dir,
    recursive = TRUE,
    showWarnings = FALSE
  )
  
  extension <- tools::file_ext(
    destination_file
  )
  
  # Prepare temporary file in destination folder
  temporary_file <- tempfile(
    pattern = ".publish_",
    tmpdir = destination_dir,
    fileext = paste0(".", extension)
  )
  
  # Backup file for rollback
  backup_file <- tempfile(
    pattern = ".rollback_",
    tmpdir = destination_dir,
    fileext = paste0(".", extension)
  )
  
  # Copy new file to temporary destination
  copied <- file.copy(
    source_file,
    temporary_file,
    overwrite = TRUE
  )
  
  if (!copied) {
    stop("Could not prepare file for publishing.")
  }
  
  on.exit({
    
    if (file.exists(temporary_file)) {
      unlink(temporary_file)
    }
    
  }, add = TRUE)
  
  had_existing_file <- file.exists(
    destination_file
  )
  
  # Archive previous file if requested
  if (
    had_existing_file &&
    !is.null(archive_file)
  ) {
    
    dir.create(
      dirname(archive_file),
      recursive = TRUE,
      showWarnings = FALSE
    )
    
    if (file.exists(archive_file)) {
      stop("Archive destination already exists.")
    }
    
    archived <- file.copy(
      destination_file,
      archive_file,
      overwrite = FALSE
    )
    
    if (!archived) {
      stop("Could not archive previous file.")
    }
  }
  
  # Move existing destination out of the way
  if (had_existing_file) {
    
    moved <- file.rename(
      destination_file,
      backup_file
    )
    
    if (!moved) {
      stop(
        "Could not replace destination file. ",
        "Check whether it is open or locked."
      )
    }
  }
  
  # Publish new file
  published <- file.rename(
    temporary_file,
    destination_file
  )
  
  if (!published) {
    
    # Restore old file
    if (had_existing_file) {
      
      restored <- file.rename(
        backup_file,
        destination_file
      )
      
      if (!restored) {
        stop(
          "Publishing failed and automatic restoration ",
          "of the previous file also failed. ",
          "Check the backup file: ", backup_file
        )
      }
    }
    
    stop("Publishing failed. Previous file restored.")
  }
  
  # Remove temporary backup after success
  if (file.exists(backup_file)) {
    unlink(backup_file)
  }
  
  message("Published: ", destination_file)
  
  invisible(destination_file)
}


# ------------------------------------------
# 4. MIGRATE EXISTING SNAPSHOTS
# ------------------------------------------

migrate_legacy_snapshots <- function(
    snapshot_root,
    archive_dir,
    baseline_file,
    fallback_snapshot
) {
  
  dir.create(
    archive_dir,
    recursive = TRUE,
    showWarnings = FALSE
  )
  
  dir.create(
    dirname(baseline_file),
    recursive = TRUE,
    showWarnings = FALSE
  )
  
  # Locate old date-based snapshots directly
  # inside the original snapshots directory.
  legacy_files <- list.files(
    snapshot_root,
    pattern = "^class3_snapshot_[0-9]{8}\\.rds$",
    full.names = TRUE,
    recursive = FALSE
  )
  
  # Extract dates from filenames
  if (length(legacy_files) > 0) {
    
    legacy_dates <- as.Date(
      sub(
        "^class3_snapshot_",
        "",
        sub(
          "\\.rds$",
          "",
          basename(legacy_files)
        )
      ),
      format = "%Y%m%d"
    )
    
    valid <- !is.na(legacy_dates)
    
    legacy_files <- legacy_files[valid]
    legacy_dates <- legacy_dates[valid]
  }
  
  # Create permanent baseline if missing.
  # Prefer the earliest available legacy snapshot.
  if (!file.exists(baseline_file)) {
    
    if (length(legacy_files) > 0) {
      
      oldest_file <- legacy_files[
        which.min(legacy_dates)
      ]
      
    } else {
      
      oldest_file <- fallback_snapshot
    }
    
    if (!file.exists(oldest_file)) {
      stop("No snapshot available for baseline creation.")
    }
    
    copied <- file.copy(
      oldest_file,
      baseline_file,
      overwrite = FALSE
    )
    
    if (!copied) {
      stop("Could not create baseline snapshot.")
    }
    
    message(
      "Baseline created from: ",
      basename(oldest_file)
    )
  }
  
  # Migrate latest available legacy snapshot
  # for each calendar month.
  if (length(legacy_files) > 0) {
    
    month_tags <- format(
      legacy_dates,
      "%Y_%m"
    )
    
    for (month_tag in unique(month_tags)) {
      
      indexes <- which(
        month_tags == month_tag
      )
      
      latest_index <- indexes[
        which.max(legacy_dates[indexes])
      ]
      
      archive_file <- file.path(
        archive_dir,
        paste0(
          "class3_snapshot_",
          month_tag,
          ".rds"
        )
      )
      
      if (!file.exists(archive_file)) {
        
        copied <- file.copy(
          legacy_files[latest_index],
          archive_file,
          overwrite = FALSE
        )
        
        if (!copied) {
          stop(
            "Could not migrate snapshot: ",
            basename(legacy_files[latest_index])
          )
        }
      }
    }
  }
  
  # Original legacy files are deliberately retained
  # until the migration has been checked manually.
  
  message("Legacy snapshot migration checked.")
  
  invisible(TRUE)
}



# ------------------------------------------
# 5. APPLY SNAPSHOT RETENTION
# ------------------------------------------

prune_snapshot_archive <- function(
    archive_dir,
    run_date = Sys.Date(),
    retention_months = 24L
) {
  
  if (retention_months < 1) {
    stop("retention_months must be at least 1.")
  }
  
  run_date <- as.Date(run_date)
  
  if (is.na(run_date)) {
    stop("Invalid run_date.")
  }
  
  snapshot_files <- list.files(
    archive_dir,
    pattern = "^class3_snapshot_[0-9]{4}_[0-9]{2}\\.rds$",
    full.names = TRUE
  )
  
  if (length(snapshot_files) == 0) {
    message("No archived snapshots found.")
    return(invisible(NULL))
  }
  
  # Extract year and month using regular expressions
  archive_names <- basename(snapshot_files)
  
  matches <- regmatches(
    archive_names,
    regexec(
      "^class3_snapshot_([0-9]{4})_([0-9]{2})\\.rds$",
      archive_names
    )
  )
  
  archive_year <- vapply(
    matches,
    function(x) {
      if (length(x) == 3) as.integer(x[2]) else NA_integer_
    },
    integer(1)
  )
  
  archive_month <- vapply(
    matches,
    function(x) {
      if (length(x) == 3) as.integer(x[3]) else NA_integer_
    },
    integer(1)
  )
  
  # Convert archive dates to numeric month indices
  archive_index <- archive_year * 12 +
    archive_month - 1
  
  # Determine current month
  date_string <- as.character(run_date)
  
  current_year <- as.integer(substr(date_string, 1, 4))
  current_month <- as.integer(substr(date_string, 6, 7))
  
  current_index <- current_year * 12 +
    current_month - 1
  
  # Calculate retention cutoff
  cutoff_index <- current_index -
    retention_months + 1
  
  # Identify snapshots outside retention period
  valid_dates <- !is.na(archive_index) &
    !is.na(archive_month) &
    archive_month >= 1 &
    archive_month <= 12
  
  old_files <- snapshot_files[
    valid_dates &
      archive_index < cutoff_index
  ]
  
  # Remove old snapshots
  if (length(old_files) > 0) {
    
    unlink(old_files)
    
    message(
      "Removed ",
      length(old_files),
      " snapshots outside retention period."
    )
    
  } else {
    
    message("No snapshots require removal.")
  }
  
  message(
    "Snapshots retained: ",
    length(list.files(
      archive_dir,
      pattern = "^class3_snapshot_[0-9]{4}_[0-9]{2}\\.rds$"
    ))
  )
  
  invisible(NULL)
}




# ------------------------------------------
# 6. KEEP ONLY LATEST RAW DOWNLOAD
# ------------------------------------------

prune_raw_downloads <- function(
    raw_dir,
    keep_file
) {
  
  if (!file.exists(keep_file)) {
    stop("Latest raw download does not exist.")
  }
  
  raw_files <- list.files(
    raw_dir,
    pattern = "^eudamed_udi_.*\\.gz$",
    full.names = TRUE
  )
  
  if (length(raw_files) == 0) {
    return(invisible(NULL))
  }
  
  keep_path <- normalizePath(
    keep_file,
    winslash = "/",
    mustWork = TRUE
  )
  
  file_paths <- normalizePath(
    raw_files,
    winslash = "/",
    mustWork = TRUE
  )
  
  old_files <- raw_files[
    file_paths != keep_path
  ]
  
  if (length(old_files) > 0) {
    
    unlink(old_files)
    
    message(
      "Removed ",
      length(old_files),
      " older raw database downloads."
    )
  }
  
  invisible(NULL)
}


# ------------------------------------------
# 7. MIGRATE EXISTING REPORTS
# ------------------------------------------

migrate_legacy_reports <- function(
    output_dir,
    archive_dir
) {
  
  dir.create(
    archive_dir,
    recursive = TRUE,
    showWarnings = FALSE
  )
  
  # Locate old date-based reports
  old_reports <- list.files(
    output_dir,
    pattern = "^EUDAMED_report_[0-9]{4}_[0-9]{2}_[0-9]{2}\\.xlsx$",
    full.names = TRUE,
    recursive = FALSE
  )
  
  for (old_file in old_reports) {
    
    destination <- file.path(
      archive_dir,
      basename(old_file)
    )
    
    if (!file.exists(destination)) {
      
      copied <- file.copy(
        old_file,
        destination,
        overwrite = FALSE
      )
      
      if (!copied) {
        stop(
          "Could not migrate report: ",
          basename(old_file)
        )
      }
    }
  }
  
  # Original reports are deliberately retained
  # until migration has been checked manually.
  
  message("Legacy report migration checked.")
  
  invisible(TRUE)
}
