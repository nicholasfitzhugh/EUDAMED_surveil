
# ==========================================
# MODULE 02: PROCESS EUDAMED DATABASE
# ==========================================

process_eudamed <- function(
    input_file,
    output_file,
    pagesize = 50000
) {
  
  library(jsonlite)
  library(dplyr)
  
  message("Starting EUDAMED processing...")
  
  if (!file.exists(input_file)) {
    stop("Input file does not exist: ", input_file)
  }
  
  # Variables to retain
  output_columns <- c(
    "ID",
    "UUID",
    "UDI_DI_DATA_ULID",
    "BASIC_UDI",
    "BASIC_UDI_DATA_UUID",
    "BASIC_UDI_DATA_ULID",
    "PRIMARY_DI",
    "TRADE_NAME",
    "DEVICE_NAME",
    "DEVICE_MODEL",
    "REFERENCE",
    "LATEST_VERSION",
    "VERSION_NUMBER",
    "NEW_DEVICE",
    "ACTIVE",
    "RISK_CLASS_ID",
    "APPLICABLE_LEGISLATION_ID",
    "DEVICE_CRITERION",
    "MEDICAL_PURPOSE",
    "NOMENCLATURE_CODE",
    "MF_NAME",
    "MF_SRN",
    "MF_ACTOR_NAMES",
    "DEVICE_STATUS_TYPE_ID",
    "STATUS_ID",
    "AR_NAME",
    "AR_SRN",
    "IMPLANTABLE",
    "STERILE",
    "CMR_SUBSTANCE",
    "ENDOCRINE_DISRUPTOR",
    "LATEX",
    "REPROCESSED",
    "HUMAN_TISSUES",
    "ANIMAL_TISSUES",
    "COMPANION_DIAGNOSTICS",
    "ADMINISTERING_MEDICINE",
    "MEASURING_FUNCTION",
    "REUSABLE",
    "SELF_TESTING",
    "NEAR_PATIENT_TESTING",
    "INSTRUMENT",
    "REAGENT",
    "SUTURES"
  )
  
  # Storage for filtered batches
  filtered_chunks <- list()
  
  chunk_number <- 0L
  records_found <- 0L
  
  # Open compressed JSONL file
  con <- gzfile(
    input_file,
    open = "rt",
    encoding = "UTF-8"
  )
  
  on.exit(
    try(close(con), silent = TRUE),
    add = TRUE
  )
  
  # Process the file in batches
  stream_in(
    con,
    pagesize = pagesize,
    verbose = TRUE,
    
    handler = function(x) {
      
      chunk_number <<- chunk_number + 1L
      
      # Check required variables
      required <- c(
        "RISK_CLASS_ID",
        "APPLICABLE_LEGISLATION_ID",
        "DEVICE_CRITERION"
      )
      
      missing <- setdiff(required, names(x))
      
      if (length(missing) > 0) {
        stop(
          "Missing required variables: ",
          paste(missing, collapse = ", ")
        )
      }
      
      # Filter target devices
      filtered <- x |>
        filter(
          as.numeric(RISK_CLASS_ID) ==
            device_filters$risk_class_id,
          
          as.numeric(APPLICABLE_LEGISLATION_ID) ==
            device_filters$legislation_id,
          
          DEVICE_CRITERION ==
            device_filters$device_criterion
        ) |>
        select(any_of(output_columns))
      
      # Store non-empty batches
      if (nrow(filtered) > 0) {
        
        filtered_chunks[[length(filtered_chunks) + 1L]] <<-
          filtered
        
        records_found <<-
          records_found + nrow(filtered)
      }
      
      message(
        "Processed batch ", chunk_number,
        ". Target records found: ", records_found
      )
    }
  )
  
  # Combine filtered batches
  result <- bind_rows(filtered_chunks)
  
  if (nrow(result) == 0) {
    stop("No matching Class III devices found.")
  }
  
  # Save filtered dataset
  saveRDS(
    result,
    output_file,
    compress = FALSE
  )
  
  message("Processing completed.")
  message("Records retained: ", nrow(result))
  message("Saved to: ", output_file)
  
  return(result)
}
