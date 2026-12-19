
# ==========================================
# MODULE 02: PROCESS EUDAMED DATABASE
# ==========================================



# ==========================================
# LOAD AND PREPARE EMDN REFERENCE
# ==========================================

load_emdn_reference <- function(emdn_file) {
  
  if (!file.exists(emdn_file)) {
    stop("EMDN reference file not found: ", emdn_file)
  }
  
  # The first Excel row contains a merged title.
  # The second row contains the actual column headers.
  raw <- openxlsx::read.xlsx(
    emdn_file,
    startRow = 2,
    colNames = TRUE,
    check.names = FALSE
  )
  
  if (ncol(raw) < 6) {
    stop("Unexpected EMDN reference structure.")
  }
  
  # Select columns by position to avoid problems
  # with spaces and special characters in headers.
  emdn <- data.frame(
    EMDN_CATEGORY_CODE = as.character(raw[[1]]),
    EMDN_CATEGORY = as.character(raw[[2]]),
    EMDN_CODE = as.character(raw[[3]]),
    EMDN_DESCRIPTION = as.character(raw[[4]]),
    EMDN_LEVEL = suppressWarnings(
      as.integer(raw[[5]])
    ),
    EMDN_TERMINAL = as.character(raw[[6]]),
    stringsAsFactors = FALSE
  )
  
  # Clean text fields
  text_columns <- c(
    "EMDN_CATEGORY_CODE",
    "EMDN_CATEGORY",
    "EMDN_CODE",
    "EMDN_DESCRIPTION",
    "EMDN_TERMINAL"
  )
  
  emdn[text_columns] <- lapply(
    emdn[text_columns],
    function(x) trimws(toupper(ifelse(
      is.na(x), NA_character_, x
    )))
  )
  
  emdn$EMDN_DESCRIPTION <- trimws(
    as.character(raw[[4]])
  )
  
  # Remove empty codes
  emdn <- emdn |>
    dplyr::filter(
      !is.na(EMDN_CODE),
      EMDN_CODE != ""
    )
  
  # Check that every EMDN code is unique
  duplicate_codes <- emdn |>
    dplyr::count(EMDN_CODE) |>
    dplyr::filter(n > 1)
  
  if (nrow(duplicate_codes) > 0) {
    stop("Duplicate EMDN codes found in reference file.")
  }
  
  # Create lookup of level-2 EMDN groups.
  # Level-2 codes have a three-character prefix,
  # for example A01.
  emdn_groups <- emdn |>
    dplyr::filter(EMDN_LEVEL == 2) |>
    dplyr::transmute(
      EMDN_GROUP_CODE = EMDN_CODE,
      EMDN_GROUP = EMDN_DESCRIPTION
    )
  
  message(
    "EMDN reference loaded: ",
    nrow(emdn),
    " codes."
  )
  
  return(
    list(
      lookup = emdn,
      groups = emdn_groups
    )
  )
}


# ==========================================
# ENRICH RECORDS USING MULTIPLE EMDN CODES
# ==========================================

enrich_emdn_records <- function(
    data,
    emdn_lookup,
    emdn_groups,
    emdn_release_label
) {
  
  library(dplyr)
  
  if (nrow(data) == 0) {
    return(data)
  }
  
  # Helper: combine unique values
  collapse_emdn <- function(x) {
    
    x <- trimws(as.character(x))
    
    x <- unique(
      x[!is.na(x) & nzchar(x)]
    )
    
    if (length(x) == 0) {
      return(NA_character_)
    }
    
    paste(x, collapse = " | ")
  }
  
  
  # Assign a temporary record identifier
  base <- data |>
    mutate(
      .record_id = row_number()
    )
  
  
  # Split comma-separated EMDN codes
  code_parts <- strsplit(
    ifelse(
      is.na(base$NOMENCLATURE_CODE),
      "",
      as.character(base$NOMENCLATURE_CODE)
    ),
    ",",
    fixed = TRUE
  )
  
  # Clean and remove duplicated codes
  code_parts <- lapply(
    code_parts,
    function(x) {
      
      x <- toupper(trimws(x))
      
      x <- unique(
        x[nzchar(x)]
      )
      
      if (length(x) == 0) {
        return(NA_character_)
      }
      
      x
    }
  )
  
  
  # Expand records so each EMDN code
  # receives its own row
  row_index <- rep(
    seq_len(nrow(base)),
    lengths(code_parts)
  )
  
  expanded <- base[
    row_index,
    ,
    drop = FALSE
  ]
  
  expanded$EMDN_CODE <- unlist(
    code_parts,
    use.names = FALSE
  )
  
  
  # Derive level-2 group code
  expanded <- expanded |>
    mutate(
      EMDN_GROUP_CODE = if_else(
        !is.na(EMDN_CODE) &
          nchar(EMDN_CODE) >= 3,
        
        substr(EMDN_CODE, 1, 3),
        
        NA_character_
      )
    )
  
  
  # Match individual EMDN codes
  expanded <- expanded |>
    left_join(
      emdn_lookup,
      by = "EMDN_CODE"
    ) |>
    left_join(
      emdn_groups,
      by = "EMDN_GROUP_CODE"
    )
  
  
  # Aggregate EMDN information back
  # to the original device records
  emdn_summary <- expanded |>
    group_by(.record_id) |>
    summarise(
      
      EMDN_CATEGORY_CODE =
        collapse_emdn(EMDN_CATEGORY_CODE),
      
      EMDN_CATEGORY =
        collapse_emdn(EMDN_CATEGORY),
      
      EMDN_GROUP_CODE =
        collapse_emdn(EMDN_GROUP_CODE),
      
      EMDN_GROUP =
        collapse_emdn(EMDN_GROUP),
      
      EMDN_DESCRIPTION =
        collapse_emdn(EMDN_DESCRIPTION),
      
      EMDN_LEVEL =
        collapse_emdn(EMDN_LEVEL),
      
      EMDN_TERMINAL =
        collapse_emdn(EMDN_TERMINAL),
      
      EMDN_MATCHED_CODES =
        collapse_emdn(
          EMDN_CODE[!is.na(EMDN_DESCRIPTION)]
        ),
      
      EMDN_UNMATCHED_CODES =
        collapse_emdn(
          EMDN_CODE[
            !is.na(EMDN_CODE) &
              is.na(EMDN_DESCRIPTION)
          ]
        ),
      
      EMDN_N_CODES = n_distinct(
        EMDN_CODE,
        na.rm = TRUE
      ),
      
      EMDN_N_MATCHED = n_distinct(
        EMDN_CODE[!is.na(EMDN_DESCRIPTION)]
      ),
      
      EMDN_N_UNMATCHED = n_distinct(
        EMDN_CODE[
          !is.na(EMDN_CODE) &
            is.na(EMDN_DESCRIPTION)
        ]
      ),
      
      .groups = "drop"
    ) |>
    mutate(
      
      EMDN_MATCH_STATUS = case_when(
        
        EMDN_N_CODES == 0 ~ "No EMDN code",
        
        EMDN_N_MATCHED == EMDN_N_CODES ~ "Matched",
        
        EMDN_N_MATCHED > 0 ~ "Partially matched",
        
        TRUE ~ "Unmatched code"
      ),
      
      EMDN_RELEASE = emdn_release_label
    )
  
  
  # Restore one row per original device record
  result <- base |>
    left_join(
      emdn_summary,
      by = ".record_id"
    ) |>
    select(-.record_id)
  
  return(result)
}


process_eudamed <- function(
    input_file,
    output_file,
    pagesize = 50000,
    emdn_file = NULL,
    emdn_release_label = "2026"
) {
  
  library(jsonlite)
  library(dplyr)
  
  if (is.null(emdn_file)) {
    emdn_file <- file.path(
      "data",
      "reference",
      "EMDN.xlsx"
    )
  }
  
  # Load EMDN reference
  emdn_reference <- load_emdn_reference(emdn_file)
  
  emdn_lookup <- emdn_reference$lookup
  emdn_groups <- emdn_reference$groups
  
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
      
      # ==========================================
      # FILTER TARGET DEVICES
      # ==========================================
      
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
      
      
      # ==========================================
      # EMDN ENRICHMENT
      # ==========================================
      
      if (nrow(filtered) > 0) {
        
        filtered <- enrich_emdn_records(
          data = filtered,
          emdn_lookup = emdn_lookup,
          emdn_groups = emdn_groups,
          emdn_release_label = emdn_release_label
        )
        
      }

      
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
