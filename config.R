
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

# Directory structure
paths <- list(
  raw = file.path(project_dir, "data", "raw"),
  snapshots = file.path(project_dir, "data", "snapshots"),
  historical = file.path(project_dir, "data", "historical"),
  output = file.path(project_dir, "output"),
  logs = file.path(project_dir, "logs"),
  reference = file.path(
    project_dir,
    "data",
    "reference"
  )
)


# EMDN reference configuration
emdn_reference_file <- file.path(
  paths$reference,
  "EMDN.xlsx"
)

# Create directories if necessary
invisible(
  lapply(
    paths,
    dir.create,
    recursive = TRUE,
    showWarnings = FALSE
  )
)


# Download settings
download_settings <- list(
  
  timeout_seconds = 7200,
  
  # Set TRUE to force a fresh download
  force_download = FALSE,
  
  # Keep original EUDAMED files for auditing
  keep_raw_files = TRUE
)

