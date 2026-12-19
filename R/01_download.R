
# ==========================================
# MODULE 01: DOWNLOAD EUDAMED DATABASE
# ==========================================

download_eudamed <- function(
    output_file,
    force_download = FALSE,
    timeout_seconds = 7200
) {
  
  
  library(httr2)
  library(jsonlite)
  
  message("Checking EUDAMED database...")
  
  dir.create(
    dirname(output_file),
    recursive = TRUE,
    showWarnings = FALSE
  )
  
  # ----------------------------------------
  # 1. REUSE EXISTING DOWNLOAD IF AVAILABLE
  # ----------------------------------------
  
  if (
    file.exists(output_file) &&
    file.info(output_file)$size > 0 &&
    !force_download
  ) {
    
    message("Existing download found. Reusing file.")
    
    return(normalizePath(
      output_file,
      winslash = "/"
    ))
  }
  
  
  # ----------------------------------------
  # 2. PREPARE TEMPORARY FILE
  # ----------------------------------------
  
  temp_file <- tempfile(
    pattern = "eudamed_download_",
    tmpdir = dirname(output_file),
    fileext = ".gz"
  )
  
  success <- FALSE
  
  on.exit({
    
    if (!success && file.exists(temp_file)) {
      unlink(temp_file)
    }
    
  }, add = TRUE)
  
  
  # ----------------------------------------
  # 3. DOWNLOAD DATABASE
  # ----------------------------------------
  
  message("Downloading EUDAMED database...")
  message("This may take some time.")
  
  # Download full EUDAMED database
  req <- request(eudamed_url) |>
    req_url_query(
      format = extraction_settings$format,
      `api-version` = extraction_settings$api_version
    ) |>
    req_headers(
      Accept = "application/json",
      `Accept-Encoding` = "identity"
    ) |>
    req_timeout(timeout_seconds)
  
  response <- req_perform(
    req,
    path = temp_file
  )
  
  # Check if download is succesfull
  status <- resp_status(response)
  
  if (status != 200) {
    stop("Unexpected HTTP status: ", status)
  }
  
  # ----------------------------------------
  # 4. VALIDATE DOWNLOAD
  # ----------------------------------------
  
  if (
    !file.exists(temp_file) ||
    is.na(file.info(temp_file)$size) ||
    file.info(temp_file)$size == 0
  ) {
    stop("Downloaded file is missing or empty.")
  }
  
  message(
    "Download size: ",
    round(file.info(temp_file)$size / 1024^3, 2),
    " GB"
  )
  
  # Test that the file is a readable gzip JSONL file
  con <- gzfile(
    temp_file,
    open = "rt",
    encoding = "UTF-8"
  )
  
  first_line <- readLines(
    con,
    n = 1,
    warn = FALSE
  )
  
  close(con)
  
  if (length(first_line) == 0 || !nzchar(first_line)) {
    stop("Downloaded file contains no readable records.")
  }
  
  tryCatch(
    jsonlite::fromJSON(first_line),
    error = function(e) {
      stop("Downloaded file is not valid JSONL: ", e$message)
    }
  )
  
  # ----------------------------------------
  # 5. MOVE VALIDATED FILE INTO PLACE
  # ----------------------------------------
  
  if (file.exists(output_file)) {
    unlink(output_file)
  }
  
  if (!file.rename(temp_file, output_file)) {
    stop("Could not move downloaded file into final location.")
  }
  
  success <- TRUE
  
  message("EUDAMED download completed successfully.")
  
  return(normalizePath(
    output_file,
    winslash = "/"
  ))
}
