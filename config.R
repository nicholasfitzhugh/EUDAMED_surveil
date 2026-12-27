
# ==========================================
# EUDAMED MONITORING
# config.R
# ==========================================

# Project directory
# Open the RStudio Project before running.
project_dir <- normalizePath(
  getwd(),
  winslash = "/"
)





emdn_release <- "2026"

# API endpoint
eudamed_url <- paste0(
  "https://api.datalake.sante.service.ec.europa.eu",
  "/eudamed-udi-full"
)

# Extraction settings
extraction_settings <- list(
  format = "json",
  api_version = "v1.0",
  pagesize = 50000
)

# Device filtering criteria
device_filters <- list(
  risk_class_id = -10, # Class 3
  legislation_id = -197, # Under MDR
  device_criterion = "STANDARD"
)


# ==========================================
# PROJECT PATHS
# ==========================================

paths <- list(
  
  # Raw EUDAMED downloads
  raw = file.path(
    project_dir, "data", "raw"
  ),
  
  # Main snapshot directory (parent)
  snapshots = file.path(
    project_dir, "data", "snapshots"
  ),
  
  # Current processed snapshot
  snapshot_current = file.path(
    project_dir, "data", "snapshots", "current"
  ),
  
  # Monthly snapshot archive
  snapshot_archive = file.path(
    project_dir, "data", "snapshots", "archive"
  ),
  
  # Permanent baseline snapshot
  snapshot_baseline = file.path(
    project_dir, "data", "snapshots", "baseline"
  ),
  
  # Historical identifiers
  historical = file.path(
    project_dir, "data", "historical"
  ),
  
  # Temporary processing files
  staging = file.path(
    project_dir, "data", "staging"
  ),
  
  # Current Excel report
  output = file.path(
    project_dir, "output"
  ),
  
  # Archived Excel reports
  report_archive = file.path(
    project_dir, "output", "archive"
  ),
  
  # Temporary Excel reports
  report_staging = file.path(
    project_dir, "output", "staging"
  ),
  
  # Logs
  logs = file.path(
    project_dir, "logs"
  ),
  
  # EMDN reference
  reference = file.path(
    project_dir, "data", "reference"
  )
)


# Create all directories
invisible(
  lapply(
    paths,
    dir.create,
    recursive = TRUE,
    showWarnings = FALSE
  )
)


# ==========================================
# RETENTION SETTINGS
# ==========================================

retention_settings <- list(
  
  # Keep 24 calendar months of snapshots
  snapshot_months = 24L,
  
  # Keep the original baseline permanently
  keep_baseline_snapshot = TRUE,
  
  # Keep only the latest successfully
  # processed raw EUDAMED download
  keep_only_latest_raw = TRUE,
  
  # Keep all archived Excel reports
  keep_all_reports = TRUE
)



# EMDN reference configuration
emdn_reference_file <- file.path(
  paths$reference,
  "EMDN.xlsx"
)

# Download settings
download_settings <- list(
  
  timeout_seconds = 7200,
  
  # Set TRUE to force a fresh download
  force_download = FALSE,
  
  # Keep original EUDAMED files for auditing
  keep_raw_files = TRUE
)

