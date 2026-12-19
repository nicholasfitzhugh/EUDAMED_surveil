
# ==========================================
# MODULE 03: COMPARE EUDAMED SNAPSHOTS
# ==========================================

compare_eudamed <- function(
    snapshot_file,
    history_dir,
    output_dir,
    run_date = Sys.Date()
) {
  
  library(dplyr)
  
  message("Starting EUDAMED comparison...")
  
  # ----------------------------------------
  # 1. CHECK INPUTS
  # ----------------------------------------
  
  if (!file.exists(snapshot_file)) {
    stop("Snapshot file not found: ", snapshot_file)
  }
  
  dir.create(
    history_dir,
    recursive = TRUE,
    showWarnings = FALSE
  )
  
  dir.create(
    output_dir,
    recursive = TRUE,
    showWarnings = FALSE
  )
  
  run_date <- as.Date(run_date)
  
  if (length(run_date) != 1 || is.na(run_date)) {
    stop("run_date must be one valid date.")
  }
  
  snapshot <- readRDS(snapshot_file)
  
  required_variables <- c(
    "UDI_DI_DATA_ULID",
    "BASIC_UDI_DATA_ULID",
    "PRIMARY_DI",
    "BASIC_UDI",
    "VERSION_NUMBER",
    "DEVICE_NAME",
    "TRADE_NAME",
    "MF_NAME",
    "MF_SRN"
  )
  
  missing_variables <- setdiff(
    required_variables,
    names(snapshot)
  )
  
  if (length(missing_variables) > 0) {
    stop(
      "Missing variables: ",
      paste(missing_variables, collapse = ", ")
    )
  }
  
  # Ensure identifiers have consistent character format
  identifier_variables <- c(
    "UDI_DI_DATA_ULID",
    "BASIC_UDI_DATA_ULID",
    "PRIMARY_DI",
    "BASIC_UDI"
  )
  
  for (v in identifier_variables) {
    
    snapshot[[v]] <- trimws(
      as.character(snapshot[[v]])
    )
    
    snapshot[[v]][snapshot[[v]] == ""] <- NA_character_
  }
  
  # Missing identifiers prevent reliable comparisons
  if (
    anyNA(snapshot$UDI_DI_DATA_ULID) ||
    anyNA(snapshot$BASIC_UDI_DATA_ULID)
  ) {
    stop("Missing ULIDs detected. Comparison aborted.")
  }
  
  
  # ----------------------------------------
  # 2. VALIDATE IDENTIFIER RELATIONSHIPS
  # ----------------------------------------
  
  udi_mapping_issues <- snapshot |>
    group_by(UDI_DI_DATA_ULID) |>
    summarise(
      n_primary_di = n_distinct(PRIMARY_DI),
      n_basic_udi = n_distinct(BASIC_UDI_DATA_ULID),
      .groups = "drop"
    ) |>
    filter(
      n_primary_di != 1 |
        n_basic_udi != 1
    )
  
  if (nrow(udi_mapping_issues) > 0) {
    stop(
      "Some UDI_DI_DATA_ULIDs map to multiple ",
      "PRIMARY_DI or BASIC_UDI_DATA_ULID values."
    )
  }
  
  basic_mapping_issues <- snapshot |>
    distinct(BASIC_UDI_DATA_ULID, BASIC_UDI) |>
    count(BASIC_UDI_DATA_ULID) |>
    filter(n != 1)
  
  if (nrow(basic_mapping_issues) > 0) {
    stop(
      "Some BASIC_UDI_DATA_ULIDs map to multiple ",
      "BASIC_UDI values."
    )
  }
  
  
  # ----------------------------------------
  # 3. COLLAPSE UDI-DI VERSIONS
  # ----------------------------------------
  
  # One row per UDI_DI_DATA_ULID.
  # Retain the highest VERSION_NUMBER.
  #
  # We do NOT use UUID or LATEST_VERSION
  # to identify new devices.
  
  snapshot <- snapshot |>
    mutate(
      .version_number = suppressWarnings(
        as.numeric(VERSION_NUMBER)
      )
    )
  
  version_information <- snapshot |>
    group_by(UDI_DI_DATA_ULID) |>
    summarise(
      n_export_records = n(),
      
      versions_in_export = paste(
        sort(unique(
          .version_number[!is.na(.version_number)]
        )),
        collapse = ", "
      ),
      
      .groups = "drop"
    )
  
  current_udi <- snapshot |>
    arrange(
      UDI_DI_DATA_ULID,
      desc(.version_number)
    ) |>
    distinct(
      UDI_DI_DATA_ULID,
      .keep_all = TRUE
    ) |>
    select(-.version_number) |>
    left_join(
      version_information,
      by = "UDI_DI_DATA_ULID"
    )
  
  # Confirm one row per UDI-DI ULID
  stopifnot(
    nrow(current_udi) ==
      n_distinct(current_udi$UDI_DI_DATA_ULID)
  )
  
  
  # ----------------------------------------
  # 4. CREATE BASIC UDI-DI FAMILY TABLE
  # ----------------------------------------
  
  # Helper function: concatenate unique
  # non-missing values.
  
  collapse_values <- function(x) {
    
    x <- as.character(x)
    
    x <- x[
      !is.na(x) &
        nzchar(trimws(x))
    ]
    
    x <- unique(x)
    
    if (length(x) == 0) {
      return(NA_character_)
    }
    
    paste(x, collapse = " | ")
  }
  
  
  current_basic <- current_udi |>
    group_by(BASIC_UDI_DATA_ULID) |>
    summarise(
      
      BASIC_UDI = first(BASIC_UDI),
      
      MF_NAME = collapse_values(MF_NAME),
      
      MF_SRN = collapse_values(MF_SRN),
      
      n_udi_di = n_distinct(UDI_DI_DATA_ULID),
      
      device_names = collapse_values(DEVICE_NAME),
      
      trade_names = collapse_values(TRADE_NAME),
      
      # EMDN enrichment
      EMDN_CATEGORY = collapse_values(EMDN_CATEGORY),
      
      EMDN_GROUP = collapse_values(EMDN_GROUP),
      
      EMDN_DESCRIPTION = collapse_values(EMDN_DESCRIPTION),
      
      EMDN_CODES = collapse_values(EMDN_MATCHED_CODES),
      
      EMDN_UNMATCHED_CODES = collapse_values(EMDN_UNMATCHED_CODES),
      
      EMDN_MATCH_STATUS = collapse_values(EMDN_MATCH_STATUS),
      
      EMDN_RELEASE = collapse_values(EMDN_RELEASE),
      
      .groups = "drop"
    )
  
  
  
  # ----------------------------------------
  # 5. DEFINE HISTORICAL DATABASE
  # ----------------------------------------
  
  basic_history_file <- file.path(
    history_dir,
    "basic_udi_history.rds"
  )
  
  udi_history_file <- file.path(
    history_dir,
    "udi_di_history.rds"
  )
  
  basic_exists <- file.exists(basic_history_file)
  
  udi_exists <- file.exists(udi_history_file)
  
  # Both files must exist, or neither must exist
  if (xor(basic_exists, udi_exists)) {
    stop(
      "Only one historical file exists. ",
      "Please investigate before continuing."
    )
  }
  
  baseline_mode <- !basic_exists && !udi_exists
  
  
  # ----------------------------------------
  # 6. FIRST RUN: ESTABLISH BASELINE
  # ----------------------------------------
  
  if (baseline_mode) {
    
    message("No historical database found.")
    message("Initialising baseline...")
    
    new_basic <- current_basic[0, ] |>
      mutate(
        first_observed_date = as.Date(character())
      )
    
    new_udi <- current_udi[0, ] |>
      mutate(
        first_observed_date = as.Date(character()),
        family_status = character()
      )
    
    version_updates <- current_udi[0, ] |>
      mutate(
        previous_version_number = integer(),
        current_version_number = integer()
      )
    
    # Save all existing device families
    basic_history <- current_basic |>
      transmute(
        BASIC_UDI_DATA_ULID,
        BASIC_UDI,
        first_observed_date = run_date,
        last_observed_date = run_date
      )
    
    # Save all existing UDI-DIs
    udi_history <- current_udi |>
      transmute(
        UDI_DI_DATA_ULID,
        PRIMARY_DI,
        BASIC_UDI_DATA_ULID,
        BASIC_UDI,
        MF_NAME,
        MF_SRN,
        first_observed_date = run_date,
        last_observed_date = run_date,
        last_version_number = suppressWarnings(
          as.integer(VERSION_NUMBER)
        )
      )
    
    comparison_status <- "BASELINE_INITIALISED"
    
    
    # ----------------------------------------
    # 7. SUBSEQUENT RUNS: COMPARE
    # ----------------------------------------
    
  } else {
    
    message("Loading historical identifiers...")
    
    basic_history <- readRDS(basic_history_file)
    
    udi_history <- readRDS(udi_history_file)
    
    # Check historical database structure
    if (
      anyDuplicated(basic_history$BASIC_UDI_DATA_ULID) ||
      anyDuplicated(udi_history$UDI_DI_DATA_ULID)
    ) {
      stop("Duplicate identifiers in historical database.")
    }
    
    # Identify new Basic UDI-DI families
    new_basic <- current_basic |>
      anti_join(
        basic_history,
        by = "BASIC_UDI_DATA_ULID"
      ) |>
      mutate(
        first_observed_date = run_date
      )
    
    new_basic_ids <- new_basic$BASIC_UDI_DATA_ULID
    
    # Identify new individual UDI-DIs
    new_udi <- current_udi |>
      anti_join(
        udi_history,
        by = "UDI_DI_DATA_ULID"
      ) |>
      mutate(
        
        first_observed_date = run_date,
        
        family_status = if_else(
          BASIC_UDI_DATA_ULID %in% new_basic_ids,
          
          "New Basic UDI-DI family",
          
          "New UDI-DI in existing family"
        )
      )
    
    # --------------------------------------
    # Detect changes in existing versions
    # --------------------------------------
    
    version_updates <- current_udi |>
      inner_join(
        udi_history |>
          select(
            UDI_DI_DATA_ULID,
            previous_version_number = last_version_number
          ),
        by = "UDI_DI_DATA_ULID"
      ) |>
      mutate(
        current_version_number = suppressWarnings(
          as.integer(VERSION_NUMBER)
        )
      ) |>
      filter(
        !is.na(previous_version_number),
        !is.na(current_version_number),
        current_version_number != previous_version_number
      )
    
    # --------------------------------------
    # Update historical Basic UDI-DIs
    # --------------------------------------
    
    basic_history <- basic_history |>
      mutate(
        last_observed_date = if_else(
          BASIC_UDI_DATA_ULID %in%
            current_basic$BASIC_UDI_DATA_ULID,
          
          run_date,
          
          as.Date(last_observed_date)
        )
      )
    
    new_basic_history <- new_basic |>
      transmute(
        BASIC_UDI_DATA_ULID,
        BASIC_UDI,
        first_observed_date,
        last_observed_date = run_date
      )
    
    basic_history <- bind_rows(
      basic_history,
      new_basic_history
    )
    
    
    # --------------------------------------
    # Update historical UDI-DIs
    # --------------------------------------
    
    current_udi_versions <- current_udi |>
      transmute(
        UDI_DI_DATA_ULID,
        present = TRUE,
        current_version_number = suppressWarnings(
          as.integer(VERSION_NUMBER)
        )
      )
    
    udi_history <- udi_history |>
      left_join(
        current_udi_versions,
        by = "UDI_DI_DATA_ULID"
      ) |>
      mutate(
        last_observed_date = if_else(
          !is.na(present),
          run_date,
          as.Date(last_observed_date)
        ),
        
        last_version_number = if_else(
          !is.na(present) &
            !is.na(current_version_number),
          
          current_version_number,
          
          as.integer(last_version_number)
        )
      ) |>
      select(
        -present,
        -current_version_number
      )
    
    new_udi_history <- new_udi |>
      transmute(
        UDI_DI_DATA_ULID,
        PRIMARY_DI,
        BASIC_UDI_DATA_ULID,
        BASIC_UDI,
        MF_NAME,
        MF_SRN,
        first_observed_date,
        last_observed_date = run_date,
        last_version_number = suppressWarnings(
          as.integer(VERSION_NUMBER)
        )
      )
    
    udi_history <- bind_rows(
      udi_history,
      new_udi_history
    )
    
    comparison_status <- "COMPARISON_COMPLETED"
  }
  
  
  # ----------------------------------------
  # 8. CREATE SUMMARY
  # ----------------------------------------
  
  comparison_summary <- data.frame(
    
    run_date = run_date,
    
    status = comparison_status,
    
    current_basic_udi_families = nrow(current_basic),
    
    current_udi_di_records = nrow(current_udi),
    
    new_basic_udi_families = nrow(new_basic),
    
    new_udi_di = nrow(new_udi),
    
    new_udi_in_new_families = sum(
      new_udi$family_status == "New Basic UDI-DI family",
      na.rm = TRUE
    ),
    
    new_udi_in_existing_families = sum(
      new_udi$family_status == "New UDI-DI in existing family",
      na.rm = TRUE
    ),
    
    registration_version_changes = nrow(version_updates)
  )
  
  
  # ----------------------------------------
  # 9. SAVE HISTORICAL DATABASE
  # ----------------------------------------
  
  saveRDS(
    basic_history,
    basic_history_file
  )
  
  saveRDS(
    udi_history,
    udi_history_file
  )
  
  
  # ----------------------------------------
  # 10. EXPORT REPORTS
  # ----------------------------------------
  
  date_tag <- format(run_date, "%Y%m%d")
  
  write.csv(
    new_basic,
    file.path(
      output_dir,
      paste0("new_basic_udi_", date_tag, ".csv")
    ),
    row.names = FALSE,
    na = ""
  )
  
  write.csv(
    new_udi,
    file.path(
      output_dir,
      paste0("new_udi_di_", date_tag, ".csv")
    ),
    row.names = FALSE,
    na = ""
  )
  
  write.csv(
    version_updates,
    file.path(
      output_dir,
      paste0("updated_udi_di_", date_tag, ".csv")
    ),
    row.names = FALSE,
    na = ""
  )
  
  write.csv(
    comparison_summary,
    file.path(
      output_dir,
      paste0("comparison_summary_", date_tag, ".csv")
    ),
    row.names = FALSE,
    na = ""
  )
  
  
  # ----------------------------------------
  # 11. DISPLAY RESULTS
  # ----------------------------------------
  
  print(comparison_summary)
  
  message("EUDAMED comparison completed.")
  
  return(
    list(
      summary = comparison_summary,
      new_basic_udi = new_basic,
      new_udi_di = new_udi,
      updated_udi_di = version_updates,
      basic_history = basic_history,
      udi_history = udi_history
    )
  )
}
