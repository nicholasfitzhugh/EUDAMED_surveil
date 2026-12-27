
# ==========================================
# MODULE 04: GENERATE EXCEL REPORT
# ==========================================

create_eudamed_report <- function(
    comparison,
    output_dir,
    run_date = Sys.Date(),
    output_file = NULL
) {
  
  library(openxlsx)
  library(dplyr)
  
  message("Creating EUDAMED Excel report...")
  
  # ----------------------------------------
  # 1. VALIDATE INPUT
  # ----------------------------------------
  
  required_objects <- c(
    "summary",
    "new_basic_udi",
    "new_udi_di",
    "updated_udi_di"
  )
  
  if (!all(required_objects %in% names(comparison))) {
    stop("The comparison object is incomplete.")
  }
  
  run_date <- as.Date(run_date)
  
  if (length(run_date) != 1 || is.na(run_date)) {
    stop("run_date must be one valid date.")
  }
  
  dir.create(
    output_dir,
    recursive = TRUE,
    showWarnings = FALSE
  )
  
  # Extract comparison results
  summary_data <- comparison$summary
  new_basic <- comparison$new_basic_udi
  new_udi <- comparison$new_udi_di
  version_changes <- comparison$updated_udi_di
  
  # ----------------------------------------
  # 2. SELECT REPORT COLUMNS
  # ----------------------------------------
  
  # New Basic UDI-DI families
  basic_columns <- c(
    "BASIC_UDI",
    "BASIC_UDI_DATA_ULID",
    "n_udi_di",
    "MF_NAME",
    "MF_SRN",
    "device_names",
    "trade_names",
    "EMDN_CATEGORY",
    "EMDN_GROUP",
    "EMDN_DESCRIPTION",
    "EMDN_CODES",
    "EMDN_RELEASE",
    "first_observed_date",
    "EMDN_UNMATCHED_CODES",
    "EMDN_MATCH_STATUS"
  )
  
  new_basic <- new_basic |>
    select(any_of(basic_columns))
  
  
  # New individual UDI-DIs
  udi_columns <- c(
    "family_status",
    "BASIC_UDI",
    "PRIMARY_DI",
    "DEVICE_NAME",
    "TRADE_NAME",
    "DEVICE_MODEL",
    "MEDICAL_PURPOSE",
    "NOMENCLATURE_CODE",
    "EMDN_CATEGORY_CODE",
    "EMDN_CATEGORY",
    "EMDN_GROUP_CODE",
    "EMDN_GROUP",
    "EMDN_DESCRIPTION",
    "EMDN_LEVEL",
    "EMDN_TERMINAL",
    "EMDN_MATCH_STATUS",
    "EMDN_RELEASE",
    "MF_NAME",
    "MF_SRN",
    "UDI_DI_DATA_ULID",
    "BASIC_UDI_DATA_ULID",
    "VERSION_NUMBER",
    "n_export_records",
    "versions_in_export",
    "first_observed_date",
    "ACTIVE",
    "IMPLANTABLE",
    "STERILE",
    "CMR_SUBSTANCE",
    "ENDOCRINE_DISRUPTOR",
    "LATEX",
    "REPROCESSED",
    "DEVICE_STATUS_TYPE_ID",
    "STATUS_ID",
    "AR_NAME",
    "AR_SRN",
    "EMDN_MATCHED_CODES",
    "EMDN_UNMATCHED_CODES",
    "EMDN_N_CODES",
    "EMDN_N_MATCHED",
    "EMDN_N_UNMATCHED",
    "EMDN_MATCH_STATUS"
  )
  
  new_udi <- new_udi |>
    select(any_of(udi_columns))
  
  
  # Existing registrations with version changes
  version_columns <- c(
    "BASIC_UDI",
    "PRIMARY_DI",
    "DEVICE_NAME",
    "TRADE_NAME",
    "DEVICE_MODEL",
    "MF_NAME",
    "MF_SRN",
    "UDI_DI_DATA_ULID",
    "BASIC_UDI_DATA_ULID",
    "previous_version_number",
    "current_version_number",
    "n_export_records",
    "versions_in_export",
    "DEVICE_STATUS_TYPE_ID",
    "STATUS_ID",
    "NOMENCLATURE_CODE",
    "EMDN_CATEGORY",
    "EMDN_GROUP",
    "EMDN_DESCRIPTION",
    "EMDN_MATCH_STATUS",
    "EMDN_MATCHED_CODES",
    "EMDN_UNMATCHED_CODES",
    "EMDN_MATCH_STATUS"
  )
  
  version_changes <- version_changes |>
    select(any_of(version_columns))
  
  
  # ----------------------------------------
  # 3. CREATE WORKBOOK AND STYLES
  # ----------------------------------------
  
  wb <- createWorkbook()
  
  # Colours
  navy <- "#1F4E78"
  blue <- "#D9EAF7"
  light_grey <- "#F2F4F7"
  white <- "#FFFFFF"
  dark_grey <- "#404040"
  
  # Main title
  title_style <- createStyle(
    fontSize = 16,
    fontColour = navy,
    textDecoration = "bold",
    fontName = "Arial"
  )
  
  # Subtitle
  subtitle_style <- createStyle(
    fontSize = 10,
    fontColour = dark_grey,
    fontName = "Arial",
    wrapText = TRUE,
    valign = "center"
  )
  
  # Column headers
  header_style <- createStyle(
    fontSize = 10,
    fontColour = white,
    fgFill = navy,
    textDecoration = "bold",
    fontName = "Arial",
    wrapText = TRUE,
    valign = "center",
    halign = "left",
    border = "Bottom",
    borderColour = white
  )
  
  # Table body
  body_style <- createStyle(
    fontSize = 10,
    fontName = "Arial",
    valign = "top"
  )
  
  # Dates
  date_style <- createStyle(
    numFmt = "yyyy-mm-dd",
    fontName = "Arial",
    fontSize = 10
  )
  
  # ----------------------------------------
  # 4. HELPER: WRITE DATA WORKSHEETS
  # ----------------------------------------
  
  write_report_sheet <- function(
    sheet_name,
    title,
    description,
    data
  ) {
    
    addWorksheet(
      wb,
      sheet_name,
      gridLines = FALSE
    )
    
    n_cols <- max(1, ncol(data))
    
    # Title
    writeData(
      wb,
      sheet_name,
      title,
      startRow = 1,
      startCol = 1
    )
    
    mergeCells(
      wb,
      sheet_name,
      cols = 1:n_cols,
      rows = 1
    )
    
    addStyle(
      wb,
      sheet_name,
      title_style,
      rows = 1,
      cols = 1,
      stack = TRUE
    )
    
    # Description
    writeData(
      wb,
      sheet_name,
      description,
      startRow = 2,
      startCol = 1
    )
    
    mergeCells(
      wb,
      sheet_name,
      cols = 1:n_cols,
      rows = 2
    )
    
    addStyle(
      wb,
      sheet_name,
      subtitle_style,
      rows = 2,
      cols = 1,
      stack = TRUE
    )
    
    # Column headers and data
    if (ncol(data) > 0) {
      
      # Identify date columns, including for empty datasets
      date_columns <- which(
        grepl("date", names(data), ignore.case = TRUE)
      )
      
      writeData(
        wb,
        sheet_name,
        data,
        startRow = 4,
        startCol = 1,
        colNames = TRUE,
        rowNames = FALSE
      )
      
      # Header formatting
      addStyle(
        wb,
        sheet_name,
        header_style,
        rows = 4,
        cols = 1:ncol(data),
        gridExpand = TRUE
      )
      
      setRowHeights(
        wb,
        sheet_name,
        rows = 4,
        heights = 32
      )
      
      # Data formatting
      if (nrow(data) > 0) {
        
        data_rows <- 5:(4 + nrow(data))
        
        addStyle(
          wb,
          sheet_name,
          body_style,
          rows = data_rows,
          cols = 1:ncol(data),
          gridExpand = TRUE
        )
        
        
        if (length(date_columns) > 0) {
          
          addStyle(
            wb,
            sheet_name,
            date_style,
            rows = data_rows,
            cols = date_columns,
            gridExpand = TRUE,
            stack = TRUE
          )
        }
        
        # Enable Excel filters
        addFilter(
          wb,
          sheet_name,
          row = 4,
          cols = 1:ncol(data)
        )
        
        # Freeze title, description and column headings
        freezePane(
          wb,
          sheet_name,
          firstActiveRow = 5,
          firstActiveCol = 1
        )
        
      } else {
        
        # Explain why worksheet is empty
        writeData(
          wb,
          sheet_name,
          "No records identified in this reporting period.",
          startRow = 5,
          startCol = 1
        )
      }
      
      # Set column widths
      widths <- pmin(
        pmax(nchar(names(data)) + 3, 14),
        30
      )
      
      # Wider columns for descriptive information
      text_columns <- intersect(
        c(
          "DEVICE_NAME",
          "TRADE_NAME",
          "MEDICAL_PURPOSE",
          "MF_NAME",
          "device_names",
          "trade_names",
          "EMDN_DESCRIPTION",
          "EMDN_CATEGORY",
          "EMDN_GROUP",
          "EMDN_UNMATCHED_CODES"
        ),
        names(data)
      )
      
      if (length(text_columns) > 0) {
        widths[match(text_columns, names(data))] <- 35
      }
      
      # Identifier columns
      id_columns <- intersect(
        c(
          "UDI_DI_DATA_ULID",
          "BASIC_UDI_DATA_ULID",
          "UDI_DI",
          "BASIC_UDI"
        ),
        names(data)
      )
      
      if (length(id_columns) > 0) {
        widths[match(id_columns, names(data))] <- 27
      }
      
      # Date columns
      if (length(date_columns) > 0) {
        widths[date_columns] <- 16
      }
      
      setColWidths(
        wb,
        sheet_name,
        cols = 1:ncol(data),
        widths = widths
      )
    }
    
    setRowHeights(
      wb,
      sheet_name,
      rows = 1,
      heights = 30
    )
    
    setColWidths(
      wb,
      sheet_name,
      cols = 1,
      widths = max(24, min(35, nchar(title) + 5))
    )
  }
  
  
  # ----------------------------------------
  # 5. CREATE REPORT WORKSHEETS
  # ----------------------------------------
  
  write_report_sheet(
    sheet_name = "New_Basic_UDI",
    title = "Newly observed device families",
    description = paste(
      "Basic UDI-DI families first observed by the",
      "EUDAMED monitoring system during this reporting period.",
      "These are not necessarily newly certified devices."
    ),
    data = new_basic
  )
  
  
  write_report_sheet(
    sheet_name = "New_UDI_DI",
    title = "Newly observed individual devices",
    description = paste(
      "New UDI-DIs, classified according to whether",
      "their Basic UDI-DI family is new or previously observed."
    ),
    data = new_udi
  )
  
  
  write_report_sheet(
    sheet_name = "Version_Changes",
    title = "Changes to existing device registrations",
    description = paste(
      "Existing UDI-DIs with a changed VERSION_NUMBER.",
      "These changes are not automatically interpreted as new",
      "devices or certificate re-issuance."
    ),
    data = version_changes
  )
  
  
  # ----------------------------------------
  # 6. CREATE SUMMARY WORKSHEET
  # ----------------------------------------
  
  addWorksheet(
    wb,
    "Run_Summary",
    gridLines = FALSE
  )
  
  # Extract summary values safely
  get_metric <- function(variable, default = 0) {
    
    if (variable %in% names(summary_data)) {
      return(summary_data[[variable]][1])
    }
    
    default
  }
  
  format_count <- function(x) {
    format(
      as.numeric(x),
      big.mark = ",",
      scientific = FALSE,
      trim = TRUE
    )
  }
  
  summary_metrics <- data.frame(
    
    Metric = c(
      "Execution date",
      "Execution status",
      "Current Basic UDI-DI families",
      "Current individual UDI-DI records",
      "New Basic UDI-DI families",
      "New individual UDI-DIs",
      "  New UDI-DIs in new families",
      "  New UDI-DIs in existing families",
      "Registration version changes"
    ),
    
    Value = c(
      as.character(get_metric("run_date", run_date)),
      as.character(get_metric("status", "UNKNOWN")),
      
      format_count(
        get_metric("current_basic_udi_families")
      ),
      
      format_count(
        get_metric("current_udi_di_records")
      ),
      
      format_count(
        get_metric("new_basic_udi_families")
      ),
      
      format_count(
        get_metric("new_udi_di")
      ),
      
      format_count(
        get_metric("new_udi_in_new_families")
      ),
      
      format_count(
        get_metric("new_udi_in_existing_families")
      ),
      
      format_count(
        get_metric("registration_version_changes")
      )
    ),
    
    stringsAsFactors = FALSE
  )
  
  writeData(
    wb,
    "Run_Summary",
    "EUDAMED – Monthly monitoring report",
    startRow = 1
  )
  
  mergeCells(
    wb,
    "Run_Summary",
    cols = 1:4,
    rows = 1
  )
  
  addStyle(
    wb,
    "Run_Summary",
    title_style,
    rows = 1,
    cols = 1
  )
  
  writeData(
    wb,
    "Run_Summary",
    paste("Report generated:", as.character(run_date)),
    startRow = 2
  )
  
  writeData(
    wb,
    "Run_Summary",
    summary_metrics,
    startRow = 4,
    startCol = 1,
    rowNames = FALSE
  )
  
  addStyle(
    wb,
    "Run_Summary",
    header_style,
    rows = 4,
    cols = 1:2,
    gridExpand = TRUE
  )
  
  if (nrow(summary_metrics) > 0) {
    
    addStyle(
      wb,
      "Run_Summary",
      body_style,
      rows = 5:(4 + nrow(summary_metrics)),
      cols = 1:2,
      gridExpand = TRUE
    )
  }
  
  setColWidths(
    wb,
    "Run_Summary",
    cols = 1,
    widths = 43
  )
  
  setColWidths(
    wb,
    "Run_Summary",
    cols = 2,
    widths = 25
  )
  
  # Reporting interpretation
  interpretation_row <- 16
  
  writeData(
    wb,
    "Run_Summary",
    "Interpretation",
    startRow = interpretation_row
  )
  
  addStyle(
    wb,
    "Run_Summary",
    createStyle(
      fontSize = 12,
      textDecoration = "bold",
      fontColour = navy
    ),
    rows = interpretation_row,
    cols = 1
  )
  
  if (
    identical(
      as.character(get_metric("status", "")),
      "BASELINE_INITIALISED"
    )
  ) {
    
    interpretation <- paste(
      "This execution established the initial historical baseline.",
      "No devices are classified as new during baseline initialisation.",
      "New-device comparisons will begin with the next successful run."
    )
    
  } else {
    
    interpretation <- paste(
      "New device records represent previously unobserved identifiers",
      "compared with the historical database. First observation does",
      "not establish the original registration or certification date."
    )
  }
  
  writeData(
    wb,
    "Run_Summary",
    interpretation,
    startRow = interpretation_row + 1
  )
  
  mergeCells(
    wb,
    "Run_Summary",
    cols = 1:4,
    rows = (interpretation_row + 1)
  )
  
  addStyle(
    wb,
    "Run_Summary",
    subtitle_style,
    rows = interpretation_row + 1,
    cols = 1,
    stack = TRUE
  )
  
  setRowHeights(
    wb,
    "Run_Summary",
    rows = interpretation_row + 1,
    heights = 45
  )
  
  
  # ----------------------------------------
  # 7. CREATE METHODOLOGY WORKSHEET
  # ----------------------------------------
  
  addWorksheet(
    wb,
    "Methodology",
    gridLines = FALSE
  )
  
  methodology <- data.frame(
    
    Topic = c(
      "Data source",
      "Risk class",
      "Legislation",
      "Device criterion",
      "Device family identifier",
      "Individual device identifier",
      "Record/version identifier",
      "New device definition",
      "Version changes",
      "Certificate verification",
      "Important limitation"
    ),
    
    Description = c(
      
      "EUDAMED public UDI full database export.",
      
      "RISK_CLASS_ID = -10 (Class III).",
      
      "APPLICABLE_LEGISLATION_ID = -197 (MDR).",
      
      "DEVICE_CRITERION = STANDARD.",
      
      "BASIC_UDI_DATA_ULID identifies the Basic UDI-DI record.",
      
      "UDI_DI_DATA_ULID identifies the UDI-DI across record versions.",
      
      "UUID identifies an individual exported record/version.",
      
      "An identifier is new when it has not appeared in the historical monitoring database.",
      
      "Changes to VERSION_NUMBER are reported separately and are not classified as new devices.",
      
      "The bulk UDI export does not contain certificate history. Initial issue versus re-issue must be verified separately.",
      
      "First observation by this monitoring system does not establish the date of registration, certification or market placement."
    ),
    
    stringsAsFactors = FALSE
  )
  
  writeData(
    wb,
    "Methodology",
    "Scope and methodology",
    startRow = 1
  )
  
  mergeCells(
    wb,
    "Methodology",
    cols = 1:2,
    rows = 1
  )
  
  addStyle(
    wb,
    "Methodology",
    title_style,
    rows = 1,
    cols = 1
  )
  
  writeData(
    wb,
    "Methodology",
    methodology,
    startRow = 3,
    startCol = 1
  )
  
  addStyle(
    wb,
    "Methodology",
    header_style,
    rows = 3,
    cols = 1:2,
    gridExpand = TRUE
  )
  
  # Create a separate style with text wrapping
  methodology_body_style <- createStyle(
    fontSize = 10,
    fontName = "Arial",
    valign = "top",
    wrapText = TRUE
  )
  
  addStyle(
    wb,
    "Methodology",
    methodology_body_style,
    rows = 4:(3 + nrow(methodology)),
    cols = 1:2,
    gridExpand = TRUE
  )
  
  setColWidths(
    wb,
    "Methodology",
    cols = 1,
    widths = 27
  )
  
  setColWidths(
    wb,
    "Methodology",
    cols = 2,
    widths = 95
  )
  
  setRowHeights(
    wb,
    "Methodology",
    rows = 4:(3 + nrow(methodology)),
    heights = 32
  )
  
  
  # ----------------------------------------
  # 9. SAVE EXCEL WORKBOOK
  # ----------------------------------------
  
  # If no explicit filename is supplied,
  # retain the previous date-based behaviour.
  
  if (is.null(output_file)) {
    
    date_tag <- format(run_date, "%Y_%m_%d")
    
    output_file <- file.path(
      output_dir,
      paste0(
        "EUDAMED_report_",
        date_tag,
        ".xlsx"
      )
    )
  }
  
  # Ensure destination directory exists
  dir.create(
    dirname(output_file),
    recursive = TRUE,
    showWarnings = FALSE
  )
  
  # Save workbook
  saveWorkbook(
    wb,
    output_file,
    overwrite = TRUE
  )
  
  message("Excel report created successfully.")
  message("Saved to: ", output_file)
  
  return(output_file)
}
