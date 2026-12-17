
# ============================================================
# BIG DATA ANALYTICS GROUP PROJECT
# Script: 09_manual_verification_processing.R
# Purpose: Consolidate manually verified disruption records
# AI-assisted (ChatGPT), 6 December 2026
# ============================================================

library(readxl)
library(dplyr)
library(stringr)
library(purrr)
library(tidyr)


# 1. Load completed manual verification workbook ------------

verification_file <- paste0(
  "01_data/manual/",
  "disruption_manual_verification (done).xlsx"
)

preverification_file <- paste0(
  "01_data/intermediate/",
  "disruption_preverification.rds"
)

stopifnot(
  file.exists(verification_file),
  file.exists(preverification_file)
)

disruption_preverification <- readRDS(
  preverification_file
)

verification_sheets <- excel_sheets(
  verification_file
)

required_sheets <- c(
  "P1_Direct_URL",
  "P2_Existing_Date",
  "P3_Text_Date",
  "P4_Manual_Search",
  "P4_Manual_Search_Done",
  "P5_Relevance_Review"
)

missing_sheets <- setdiff(
  required_sheets,
  verification_sheets
)

if (length(missing_sheets) > 0L) {
  stop(
    "Missing verification worksheets: ",
    paste(missing_sheets, collapse = ", ")
  )
}

# Import all columns as text to preserve mixed date formats
# and manually entered verification information.

verification_list <- setNames(
  lapply(
    required_sheets,
    function(sheet_name) {
      read_excel(
        verification_file,
        sheet = sheet_name,
        col_types = "text"
      )
    }
  ),
  required_sheets
)

print(verification_sheets)


# 2. Define expected verification columns -------------------

reference_columns <- c(
  "record_id",
  "duplicate_group_id",
  "duplicate_group_size",
  "verification_priority",
  "verification_reason",
  "search_year",
  "search_keyword",
  "source_file",
  "relevance_candidate",
  "is_truncated",
  "collected_date",
  "collected_date_source",
  "extracted_dates",
  "original_url",
  "original_text",
  "verified_post_date",
  "verified_event_date",
  "verified_url",
  "verified_full_text",
  "relevance_status",
  "verification_status",
  "duplicate_of_record_id",
  "verification_notes",
  "verified_by"
)

manual_columns <- c(
  "verified_post_date",
  "verified_event_date",
  "verified_url",
  "verified_full_text",
  "relevance_status",
  "verification_status",
  "duplicate_of_record_id",
  "verification_notes",
  "verified_by"
)

# Identify populated text values.

has_value <- function(x) {
  !is.na(x) & str_trim(as.character(x)) != ""
}


# 3. Audit worksheet dimensions and schemas -----------------

schema_check <- imap_dfr(
  verification_list,
  function(df, sheet_name) {
    
    tibble(
      worksheet = sheet_name,
      
      identical_columns = identical(
        names(df), reference_columns
      ),
      
      extra_columns = paste(
        setdiff(names(df), reference_columns),
        collapse = "; "
      ),
      
      missing_columns = paste(
        setdiff(reference_columns, names(df)),
        collapse = "; "
      )
    )
  }
)

print(schema_check, n = Inf, width = Inf)

# Essential identifiers must exist in every worksheet.

essential_columns <- c(
  "record_id",
  "source_file",
  "original_text",
  "verification_priority"
)

stopifnot(
  all(map_lgl(
    verification_list,
    ~ all(essential_columns %in% names(.x))
  ))
)

sheet_audit <- imap_dfr(
  verification_list,
  function(df, sheet_name) {
    
    tibble(
      worksheet = sheet_name,
      total_rows = nrow(df),
      
      valid_records = sum(
        has_value(df$record_id)
      ),
      
      unique_record_ids = n_distinct(
        str_trim(df$record_id[has_value(df$record_id)])
      ),
      
      total_columns = ncol(df)
    )
  }
)

print(sheet_audit, n = Inf, width = Inf)


# 4. Identify records without valid IDs ---------------------

# Preserve unidentified worksheet rows for auditing
# before excluding them from the analytical dataset.

rows_without_id <- imap_dfr(
  verification_list,
  function(df, sheet_name) {
    
    df %>%
      mutate(
        worksheet = sheet_name,
        excel_row = row_number() + 1L
      ) %>%
      filter(!has_value(record_id))
  }
)

print(rows_without_id, width = Inf)


# 5. Standardise verification worksheets --------------------

# Retain the original 24 verification columns.
# Missing non-essential columns are represented as NA.
# The source workbook is never modified.

verification_valid <- map(
  verification_list,
  function(df) {
    
    missing_columns <- setdiff(
      reference_columns,
      names(df)
    )
    
    for (column in missing_columns) {
      df[[column]] <- rep(NA_character_, nrow(df))
    }
    
    df <- df %>%
      select(all_of(reference_columns)) %>%
      filter(has_value(record_id)) %>%
      mutate(
        record_id = str_trim(record_id)
      )
    
    # Record IDs must be positive whole numbers.
    
    valid_ids <- str_detect(
      df$record_id,
      "^[0-9]+$"
    )
    
    stopifnot(
      all(valid_ids)
    )
    
    df <- df %>%
      mutate(
        record_id = as.integer(record_id)
      )
    
    stopifnot(
      !anyNA(df$record_id),
      all(df$record_id > 0L),
      anyDuplicated(df$record_id) == 0L
    )
    
    df
  }
)

stopifnot(
  all(map_lgl(
    verification_valid,
    ~ identical(names(.x), reference_columns)
  ))
)


# 6. Reconcile original and completed P4 worksheets ---------

# The completed P4 worksheet is the authoritative version.
# The original P4 worksheet is retained for auditing only.

p4_original <- verification_valid[["P4_Manual_Search"]]

p4_done <- verification_valid[["P4_Manual_Search_Done"]]

p4_missing_from_done <- setdiff(
  p4_original$record_id,
  p4_done$record_id
)

p4_extra_in_done <- setdiff(
  p4_done$record_id,
  p4_original$record_id
)

p4_id_check <- tibble(
  original_records = nrow(p4_original),
  done_records = nrow(p4_done),
  
  matching_ids = length(
    intersect(
      p4_original$record_id,
      p4_done$record_id
    )
  ),
  
  missing_from_done = length(
    p4_missing_from_done
  ),
  
  extra_in_done = length(
    p4_extra_in_done
  ),
  
  identical_id_sets = setequal(
    p4_original$record_id,
    p4_done$record_id
  )
)

print(p4_id_check, width = Inf)

stopifnot(
  p4_id_check$identical_id_sets
)

# Align both worksheets using their original record IDs.

p4_original_sorted <- p4_original %>%
  arrange(record_id)

p4_done_sorted <- p4_done %>%
  arrange(record_id)

stopifnot(
  identical(
    p4_original_sorted$record_id,
    p4_done_sorted$record_id
  )
)


# 7. Audit changes in manual verification fields ------------

p4_field_audit <- map_dfr(
  manual_columns,
  function(column) {
    
    old <- p4_original_sorted[[column]]
    new <- p4_done_sorted[[column]]
    
    old_present <- has_value(old)
    new_present <- has_value(new)
    
    tibble(
      field = column,
      
      original_populated = sum(old_present),
      done_populated = sum(new_present),
      
      only_original = sum(
        old_present & !new_present
      ),
      
      only_done = sum(
        !old_present & new_present
      ),
      
      both_identical = sum(
        old_present & new_present & old == new,
        na.rm = TRUE
      ),
      
      both_different = sum(
        old_present & new_present & old != new,
        na.rm = TRUE
      ),
      
      both_missing = sum(
        !old_present & !new_present
      )
    )
  }
)

print(p4_field_audit, n = Inf, width = Inf)


# 8. Preserve original-only verification evidence -----------

# Identify fields populated in the original P4 worksheet
# but missing in the completed worksheet.
#
# These values are retained for review but are not
# automatically restored into the completed worksheet.

p4_recovery_candidates <- map_dfr(
  manual_columns,
  function(column) {
    
    tibble(
      record_id = p4_original_sorted$record_id,
      field = column,
      original_value = p4_original_sorted[[column]],
      done_value = p4_done_sorted[[column]]
    ) %>%
      filter(
        has_value(original_value),
        !has_value(done_value)
      )
  }
)

p4_recovery_ids <- p4_recovery_candidates %>%
  distinct(record_id)

p4_recovery_status <- p4_done %>%
  semi_join(
    p4_recovery_ids,
    by = "record_id"
  ) %>%
  count(
    relevance_status,
    verification_status,
    sort = TRUE
  )

print(p4_recovery_status, n = Inf, width = Inf)


# 9. Consolidate authoritative verification worksheets -------

# Exclude the original P4 worksheet to prevent duplication.
# Use the completed P4 worksheet instead.

master_sheets <- c(
  "P1_Direct_URL",
  "P2_Existing_Date",
  "P3_Text_Date",
  "P4_Manual_Search_Done",
  "P5_Relevance_Review"
)

disruption_master <- bind_rows(
  verification_valid[master_sheets],
  .id = "source_sheet"
) %>%
  arrange(record_id) %>%
  relocate(
    source_sheet,
    .after = record_id
  )

master_integrity <- disruption_master %>%
  summarise(
    total_records = n(),
    unique_record_ids = n_distinct(record_id),
    duplicated_ids = sum(duplicated(record_id)),
    missing_ids = sum(is.na(record_id)),
    minimum_id = min(record_id),
    maximum_id = max(record_id)
  )

print(master_integrity, width = Inf)

master_sheet_summary <- disruption_master %>%
  count(source_sheet, name = "records")

print(master_sheet_summary, n = Inf)


# 10. Validate against original pre-verification dataset ------

original_ids <- as.integer(
  disruption_preverification$record_id
)

master_ids <- disruption_master$record_id

missing_original_ids <- setdiff(
  original_ids,
  master_ids
)

unexpected_master_ids <- setdiff(
  master_ids,
  original_ids
)

master_id_validation <- tibble(
  original_records = length(original_ids),
  master_records = length(master_ids),
  
  matching_ids = length(
    intersect(original_ids, master_ids)
  ),
  
  missing_original_ids = length(
    missing_original_ids
  ),
  
  unexpected_master_ids = length(
    unexpected_master_ids
  ),
  
  identical_id_sets = setequal(
    original_ids, master_ids
  )
)

print(master_id_validation, width = Inf)

stopifnot(
  !anyNA(original_ids),
  anyDuplicated(original_ids) == 0L,
  
  nrow(disruption_master) ==
    nrow(disruption_preverification),
  
  nrow(disruption_master) == 1566L,
  
  !anyNA(disruption_master$record_id),
  
  anyDuplicated(
    disruption_master$record_id
  ) == 0L,
  
  setequal(original_ids, master_ids)
)


# 11. Validate original record information -------------------

# Confirm that manual verification records still correspond
# to the correct originally collected announcements.

original_reference <- disruption_preverification %>%
  transmute(
    record_id = as.integer(record_id),
    
    expected_source_file = as.character(
      source_file
    ),
    
    expected_original_text = as.character(
      text
    ),
    
    expected_priority = as.character(
      verification_priority
    )
  )

# Normalise line endings and surrounding whitespace only
# for comparison. Original stored text remains unchanged.

normalise_comparison_text <- function(x) {
  
  x <- as.character(x)
  
  x <- str_replace_all(
    x,
    "\r\n?",
    "\n"
  )
  
  str_trim(x)
}

same_text <- function(x, y) {
  
  x <- normalise_comparison_text(x)
  y <- normalise_comparison_text(y)
  
  (is.na(x) & is.na(y)) |
    (!is.na(x) & !is.na(y) & x == y)
}

original_record_validation <- disruption_master %>%
  select(
    record_id,
    source_file,
    original_text,
    verification_priority
  ) %>%
  left_join(
    original_reference,
    by = "record_id",
    relationship = "one-to-one"
  ) %>%
  mutate(
    source_file_matches = same_text(
      source_file,
      expected_source_file
    ),
    
    original_text_matches = same_text(
      original_text,
      expected_original_text
    ),
    
    priority_matches = same_text(
      verification_priority,
      expected_priority
    )
  )

original_record_mismatches <- original_record_validation %>%
  filter(
    !source_file_matches |
      !original_text_matches |
      !priority_matches
  )

original_record_audit <- original_record_validation %>%
  summarise(
    checked_records = n(),
    
    matching_source_files = sum(
      source_file_matches
    ),
    
    matching_original_texts = sum(
      original_text_matches
    ),
    
    matching_priorities = sum(
      priority_matches
    )
  )

print(original_record_audit, width = Inf)

if (nrow(original_record_mismatches) > 0L) {
  
  saveRDS(
    original_record_mismatches,
    "03_outputs/audit/disruption_original_record_mismatches.rds"
  )
  
  stop(
    "Original record information differs from the ",
    "manual verification workbook. Review the mismatch audit."
  )
}


# 12. Audit relevance and verification status ----------------

relevance_summary <- disruption_master %>%
  count(
    relevance_status,
    sort = TRUE
  )

verification_summary <- disruption_master %>%
  count(
    verification_status,
    sort = TRUE
  )

master_status_summary <- disruption_master %>%
  count(
    relevance_status,
    verification_status,
    sort = TRUE
  )

print(relevance_summary, n = Inf)
print(verification_summary, n = Inf)
print(master_status_summary, n = Inf, width = Inf)

# Missing, uncertain and unresolved verification records
# remain in the master dataset for subsequent screening.


# 13. Audit availability of manually verified information ----

manual_field_coverage <- map_dfr(
  manual_columns,
  function(column) {
    
    x <- disruption_master[[column]]
    
    tibble(
      field = column,
      total_records = length(x),
      available_records = sum(has_value(x)),
      missing_records = sum(!has_value(x)),
      
      coverage_percentage = round(
        100 * mean(has_value(x)),
        2
      )
    )
  }
)

print(manual_field_coverage, n = Inf, width = Inf)


# 14. Export consolidated dataset and reconciliation audits --

dir.create(
  "01_data/intermediate",
  recursive = TRUE,
  showWarnings = FALSE
)

dir.create(
  "03_outputs/audit",
  recursive = TRUE,
  showWarnings = FALSE
)

saveRDS(
  list(
    original = p4_original,
    done = p4_done,
    id_check = p4_id_check,
    missing_from_done = p4_missing_from_done,
    extra_in_done = p4_extra_in_done,
    field_audit = p4_field_audit,
    recovery_candidates = p4_recovery_candidates,
    recovery_status = p4_recovery_status
  ),
  "03_outputs/audit/disruption_p4_reconciliation_audit.rds"
)

saveRDS(
  list(
    sheet_audit = sheet_audit,
    schema_check = schema_check,
    rows_without_id = rows_without_id,
    master_integrity = master_integrity,
    master_sheet_summary = master_sheet_summary,
    master_id_validation = master_id_validation,
    original_record_audit = original_record_audit,
    original_record_mismatches = original_record_mismatches,
    relevance_summary = relevance_summary,
    verification_summary = verification_summary,
    master_status_summary = master_status_summary,
    manual_field_coverage = manual_field_coverage
  ),
  "03_outputs/audit/disruption_manual_verification_audit.rds"
)

saveRDS(
  disruption_master,
  "01_data/intermediate/disruption_master_consolidated.rds"
)


# 15. Validate exported files -------------------------------

output_files <- c(
  "01_data/intermediate/disruption_master_consolidated.rds",
  "03_outputs/audit/disruption_p4_reconciliation_audit.rds",
  "03_outputs/audit/disruption_manual_verification_audit.rds"
)

stopifnot(
  all(file.exists(output_files)),
  all(file.info(output_files)$size > 0)
)

message("Manual verification processing completed.")
message("Consolidated records: ", nrow(disruption_master))
message("Unique records: ", n_distinct(disruption_master$record_id))
message("Total columns: ", ncol(disruption_master))
message("Ready for disruption date normalisation.")