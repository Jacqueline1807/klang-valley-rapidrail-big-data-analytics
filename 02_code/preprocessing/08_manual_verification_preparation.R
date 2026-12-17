
# ============================================================
# BIG DATA ANALYTICS GROUP PROJECT
# Script: 08_disruption_verification_template.R
# Purpose: Generate the manual verification Excel workbook
# AI-assisted (ChatGPT), 6 December 2026
# ============================================================


# 1. Load required packages ----------------------------------

# dplyr prepares and organises the verification dataset.
# purrr converts extracted date lists into text values.
# openxlsx creates and formats the Excel workbook.

library(dplyr)
library(purrr)
library(openxlsx)


# 2. Load the pre-verification dataset -----------------------

# Import the dataset generated during the previous
# disruption preprocessing stage.

disruption_clean <- readRDS(
  file.path(
    "01_data",
    "intermediate",
    "disruption_preverification.rds"
  )
)

# Confirm that all original records are retained.

stopifnot(
  nrow(disruption_clean) == 1566L,
  anyDuplicated(disruption_clean$record_id) == 0
)


# 3. Prepare the manual verification table -------------------

# Convert extracted date lists into text strings so that
# multiple candidate dates can be displayed in one Excel cell.
#
# Preserve the original record identifiers, source metadata,
# collected dates, URLs and announcement text.

verification_table <- disruption_clean %>%
  mutate(
    
    extracted_dates = map_chr(
      text_date_matches,
      ~ paste(.x, collapse = "; ")
    )
    
  ) %>%
  transmute(
    
    # Original record information --------------------------
    
    record_id,
    duplicate_group_id,
    duplicate_group_size,
    verification_priority,
    verification_reason,
    search_year,
    search_keyword,
    source_file,
    relevance_candidate,
    is_truncated,
    
    collected_date = date,
    
    collected_date_source = date_source,
    
    extracted_dates,
    
    original_url = url,
    
    original_text = text,
    
    
    # Manual verification fields ---------------------------
    
    # These fields are intentionally blank because they
    # require human verification of the original evidence.
    
    verified_post_date = NA_character_,
    
    verified_event_date = NA_character_,
    
    verified_url = NA_character_,
    
    verified_full_text = NA_character_,
    
    relevance_status = NA_character_,
    
    verification_status = "Pending",
    
    duplicate_of_record_id = NA_integer_,
    
    verification_notes = NA_character_,
    
    verified_by = NA_character_
    
  ) %>%
  
  # Arrange records according to the original verification
  # priority and grouping order.
  
  arrange(
    verification_priority,
    search_year,
    duplicate_group_id,
    record_id
  )


# 4. Validate the verification table -------------------------

# Ensure that the workbook will contain all original
# records and the expected 24 columns.

stopifnot(
  
  nrow(verification_table) ==
    nrow(disruption_clean),
  
  ncol(verification_table) == 24L,
  
  anyDuplicated(
    verification_table$record_id
  ) == 0,
  
  setequal(
    verification_table$record_id,
    disruption_clean$record_id
  )
  
)

# Display the number of records assigned to each priority.

print(
  verification_table %>%
    count(
      verification_priority,
      verification_reason
    )
)


# 5. Define the Excel worksheets -----------------------------

# Each worksheet represents a different method or
# priority of manual verification.

sheet_names <- c(
  "P1_Direct_URL",
  "P2_Existing_Date",
  "P3_Text_Date",
  "P4_Manual_Search",
  "P5_Relevance_Review"
)

# Initialise an empty Excel workbook.

wb <- createWorkbook()


# 6. Define workbook formatting ------------------------------

# Blue headers identify automatically collected
# or generated information.

original_header <- createStyle(
  fgFill = "#1F4E78",
  fontColour = "#FFFFFF",
  textDecoration = "bold",
  wrapText = TRUE
)

# Green headers identify fields requiring manual input.

manual_header <- createStyle(
  fgFill = "#548235",
  fontColour = "#FFFFFF",
  textDecoration = "bold",
  wrapText = TRUE
)

# Wrap long text and align it to the top of each cell
# to improve readability during manual verification.

wrap_style <- createStyle(
  wrapText = TRUE,
  valign = "top"
)


# 7. Generate the five verification worksheets ---------------

# Repeat the workbook creation and formatting process
# for each verification priority.

for (i in seq_along(sheet_names)) {
  
  # Select records belonging to the current priority.
  
  sheet_data <- verification_table %>%
    filter(verification_priority == i)
  
  # Create the corresponding worksheet.
  
  addWorksheet(
    wb,
    sheet_names[i]
  )
  
  # Write the selected records and enable column filters.
  
  writeData(
    wb,
    sheet = sheet_names[i],
    x = sheet_data,
    withFilter = TRUE
  )
  
  
  # 7.1 Format the original information headers ------------
  
  # Columns 1-15 contain collected and automatically
  # generated information.
  
  addStyle(
    wb,
    sheet = sheet_names[i],
    style = original_header,
    rows = 1,
    cols = 1:15,
    gridExpand = TRUE
  )
  
  
  # 7.2 Format the manual verification headers -------------
  
  # Columns 16-24 contain fields for manual verification.
  
  addStyle(
    wb,
    sheet = sheet_names[i],
    style = manual_header,
    rows = 1,
    cols = 16:24,
    gridExpand = TRUE
  )
  
  
  # 7.3 Freeze the header row and record ID column ----------
  
  # Keep column headers and record identifiers visible
  # when scrolling through large worksheets.
  
  freezePane(
    wb,
    sheet = sheet_names[i],
    firstRow = TRUE,
    firstCol = TRUE
  )
  
  
  # 7.4 Adjust column widths -------------------------------
  
  # Apply a standard width to all columns.
  
  setColWidths(
    wb,
    sheet = sheet_names[i],
    cols = 1:24,
    widths = 18
  )
  
  # Use wider columns for long announcement text,
  # verified full text and verification notes.
  
  setColWidths(
    wb,
    sheet = sheet_names[i],
    cols = c(15, 19, 23),
    widths = 65
  )
  
  # Provide additional space for descriptions,
  # filenames, relevance categories and URLs.
  
  setColWidths(
    wb,
    sheet = sheet_names[i],
    cols = c(5, 8, 9, 14, 18),
    widths = 35
  )
  
  
  # 7.5 Adjust the header row height -----------------------
  
  setRowHeights(
    wb,
    sheet = sheet_names[i],
    rows = 1,
    heights = 32
  )
  
  
  # 7.6 Format the data rows ------------------------------
  
  # Apply row formatting only if the worksheet contains
  # records. This also handles empty priority groups safely.
  
  if (nrow(sheet_data) > 0) {
    
    data_rows <- seq_len(nrow(sheet_data)) + 1L
    
    # Increase row height for long announcement text.
    
    setRowHeights(
      wb,
      sheet = sheet_names[i],
      rows = data_rows,
      heights = 85
    )
    
    # Enable text wrapping across all data columns.
    
    addStyle(
      wb,
      sheet = sheet_names[i],
      style = wrap_style,
      rows = data_rows,
      cols = 1:24,
      gridExpand = TRUE,
      stack = TRUE
    )
    
    
    # 7.7 Add relevance status dropdown -------------------
    
    # Standardise manual relevance classifications
    # to prevent inconsistent spelling or labels.
    
    dataValidation(
      wb,
      sheet = sheet_names[i],
      cols = 20,
      rows = data_rows,
      type = "list",
      value = '"Relevant,Irrelevant,Uncertain"'
    )
    
    
    # 7.8 Add verification status dropdown ----------------
    
    # Record the outcome of manual verification using
    # the original predefined status categories.
    
    dataValidation(
      wb,
      sheet = sheet_names[i],
      cols = 21,
      rows = data_rows,
      type = "list",
      value = paste0(
        '"Pending,Verified,Partially verified,',
        'Not found,Confirmed duplicate"'
      )
    )
    
  }
  
}


# 8. Export the manual verification template -----------------

# Define the output location for the blank template.

template_path <- file.path(
  "01_data",
  "manual",
  "disruption_manual_verification.xlsx"
)

# Define the location of the existing completed workbook.
#
# This file contains the previously completed manual work
# and must never be overwritten by this script.

completed_path <- file.path(
  "01_data",
  "manual",
  "disruption_manual_verification (done).xlsx"
)

# Ensure that the template and completed workbook
# have different output paths.

stopifnot(template_path != completed_path)

# Save the template only if it does not already exist.
#
# overwrite = FALSE provides an additional safeguard
# against accidental replacement of existing work.

if (!file.exists(template_path)) {
  
  saveWorkbook(
    wb,
    template_path,
    overwrite = FALSE
  )
  
  message("Manual verification template generated.")
  
} else {
  
  message("Existing verification template retained.")
  
}


# 9. Verify the exported workbook ----------------------------

# Confirm that the template file exists.

stopifnot(file.exists(template_path))

# Retrieve the worksheet names from the saved workbook.

exported_sheets <- getSheetNames(
  template_path
)

print(exported_sheets)

# Ensure all five expected worksheets are present.

stopifnot(
  identical(
    exported_sheets,
    sheet_names
  )
)

# Count the number of records exported to each worksheet.

exported_counts <- sapply(
  
  sheet_names,
  
  function(s) {
    
    nrow(
      read.xlsx(
        template_path,
        sheet = s
      )
    )
    
  }
  
)

# Calculate the expected number of records per priority.

expected_counts <- sapply(
  
  seq_along(sheet_names),
  
  function(i) {
    
    sum(
      verification_table$verification_priority == i
    )
    
  }
  
)

# Verify that each worksheet contains the expected
# number of records.

stopifnot(
  
  all(exported_counts == expected_counts),
  
  sum(exported_counts) ==
    nrow(verification_table)
  
)

# Confirm that record IDs and their worksheet assignments
# match the current pre-verification dataset.

for (i in seq_along(sheet_names)) {
  
  exported_data <- read.xlsx(
    template_path,
    sheet = sheet_names[i]
  )
  
  expected_ids <- verification_table %>%
    filter(verification_priority == i) %>%
    pull(record_id)
  
  stopifnot(
    identical(
      as.integer(exported_data$record_id),
      as.integer(expected_ids)
    )
  )
  
}


# 10. Save the verification workbook audit -------------------

# Record the expected and exported number of records
# for each verification priority.

template_audit <- data.frame(
  
  worksheet = sheet_names,
  
  expected_records = expected_counts,
  
  exported_records = unname(exported_counts),
  
  row.names = NULL
  
) %>%
  
  mutate(
    validation_passed =
      expected_records == exported_records
  )

print(template_audit)

# Save the workbook generation audit separately.

saveRDS(
  
  template_audit,
  
  file.path(
    "03_outputs",
    "audit",
    "disruption_verification_template_audit.rds"
  )
  
)


# 11. Check the completed verification workbook --------------

# Check whether the previously completed workbook
# has been copied into the correct project folder.
#
# Do not modify or import its verification results yet.

if (file.exists(completed_path)) {
  
  message("Completed manual verification workbook found.")
  
} else {
  
  warning(
    "Completed manual verification workbook not found."
  )
  
}

message("Verification template stage completed.")
message("Total records exported: ", sum(exported_counts))
message("Template location: ", template_path)
