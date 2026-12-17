
# ============================================================
# BIG DATA ANALYTICS GROUP PROJECT
# Script: 06_disruption_ingestion.R
# Purpose: Ingest Rapid KL Facebook disruption reports
# ============================================================


# 1. Load required packages ----------------------------------

# jsonlite imports semi-structured JSON data into R.
# dplyr combines and manipulates datasets.
# stringr extracts and inspects text-based information.

library(jsonlite)
library(dplyr)
library(stringr)


# 2. Locate the original JSON files --------------------------

# Define the directory containing the previously collected
# Rapid KL Facebook announcements.

raw_disruption_dir <- file.path(
  "01_data",
  "raw",
  "disruption_raw"
)

stopifnot(dir.exists(raw_disruption_dir))

# Identify all JSON files in the directory.
#
# Retain the original list.files() ordering because
# record identifiers depend on the order in which
# files and their records are combined.

json_files <- list.files(
  path = raw_disruption_dir,
  pattern = "\\.json$",
  full.names = TRUE
)

# Display the original filenames and their order.

print(basename(json_files))

# Expect one file per search keyword for each of four years.

stopifnot(length(json_files) == 12L)


# 3. Import JSON datasets ------------------------------------

# Read each JSON file separately into a list of data frames.
# No cleaning or text modification is performed here.

disruption_list <- lapply(
  json_files,
  fromJSON
)

# Use the original filenames as list identifiers.
# These names will later identify the source of each record.

names(disruption_list) <- basename(json_files)

# Verify that every JSON file contains a data frame.

stopifnot(
  all(
    vapply(
      disruption_list,
      is.data.frame,
      logical(1)
    )
  )
)

# Inspect the number of records in each JSON file.

print(sapply(disruption_list, nrow))

# Inspect column names across the different JSON files.

print(lapply(disruption_list, names))


# 4. Combine the disruption datasets -------------------------

# Combine all JSON datasets vertically.
#
# The source_file column records the original JSON filename.
# bind_rows() fills unavailable columns with NA when the
# JSON files have slightly different structures.

disruption_raw <- bind_rows(
  disruption_list,
  .id = "source_file"
)

# Ensure the essential collected fields are available.

required_columns <- c(
  "source_file",
  "text",
  "date",
  "date_source",
  "url"
)

stopifnot(
  all(required_columns %in% names(disruption_raw))
)


# 5. Generate record identifiers and source metadata ---------

# Assign a unique record identifier to each raw record.
#
# Extract the search year and search keyword directly
# from the original filename.
#
# Important:
# search_year represents the search collection category,
# not necessarily the actual publication or event year.

disruption_raw <- disruption_raw %>%
  mutate(
    
    record_id = row_number(),
    
    search_year = as.integer(
      str_extract(source_file, "20[0-9]{2}")
    ),
    
    search_keyword = str_extract(
      source_file,
      "gangguan|kelewatan|kemaskini"
    )
    
  ) %>%
  
  # Place the identifying metadata at the beginning
  # of the dataset for easier inspection.
  
  relocate(
    record_id,
    source_file,
    search_year,
    search_keyword
  )


# 6. Validate the combined dataset ---------------------------

# Verify that every record from the original JSON files
# is preserved after combining the datasets.

stopifnot(
  nrow(disruption_raw) ==
    sum(sapply(disruption_list, nrow))
)

# Ensure that the generated record identifiers are unique
# and that the source metadata was successfully extracted.

stopifnot(
  anyDuplicated(disruption_raw$record_id) == 0,
  !anyNA(disruption_raw$search_year),
  !anyNA(disruption_raw$search_keyword),
  
  all(disruption_raw$search_year %in% 2023:2026),
  
  all(
    disruption_raw$search_keyword %in%
      c("gangguan", "kelewatan", "kemaskini")
  )
)

# Verify that all 12 year-keyword combinations exist.

source_combinations <- disruption_raw %>%
  distinct(search_year, search_keyword)

stopifnot(nrow(source_combinations) == 12L)

# Compare against the previous collection size.
#
# A different number of records requires investigation
# because the existing manual verification workbook
# depends on the original record identifiers.

if (nrow(disruption_raw) != 1566L) {
  
  stop(
    "Unexpected disruption record count. ",
    "Expected 1566 records but found ",
    nrow(disruption_raw),
    ". Check the original JSON files."
  )
  
}


# 7. Inspect the combined dataset ----------------------------

# Display dimensions, column names and data types.

print(dim(disruption_raw))
print(names(disruption_raw))
glimpse(disruption_raw)

# Convert the combined dataset into a tibble for
# consistent printing and subsequent preprocessing.

disruption_raw <- tibble::as_tibble(disruption_raw)

print(head(disruption_raw, 5), width = Inf)


# 8. Summarise collection coverage ---------------------------

# Count the number of collected records for each search
# year and keyword.
#
# These counts represent collected records, not unique
# disruption events.

disruption_collection_summary <- disruption_raw %>%
  count(
    search_year,
    search_keyword,
    name = "total_records"
  )

print(
  disruption_collection_summary,
  n = Inf
)


# 9. Audit missing values ------------------------------------

# Count missing values and empty strings in each column.
#
# Missing information is reported but not removed or
# imputed during ingestion.

missing_summary <- data.frame(
  
  column = names(disruption_raw),
  
  missing_count = sapply(
    disruption_raw,
    function(x) {
      
      sum(
        is.na(x) |
          trimws(as.character(x)) == ""
      )
      
    }
  ),
  
  row.names = NULL
  
) %>%
  
  mutate(
    missing_percentage = round(
      missing_count / nrow(disruption_raw) * 100,
      2
    )
  )

print(missing_summary, row.names = FALSE)


# 10. Audit collected date availability ----------------------

# Examine the availability of collected publication dates.
#
# A non-empty collected date does not necessarily mean
# that the date is accurate or has been manually verified.

date_availability <- disruption_raw %>%
  group_by(
    search_year,
    search_keyword
  ) %>%
  summarise(
    
    total_records = n(),
    
    available_dates = sum(
      !is.na(date) &
        str_trim(date) != ""
    ),
    
    missing_dates =
      total_records - available_dates,
    
    date_coverage = round(
      available_dates / total_records * 100,
      2
    ),
    
    .groups = "drop"
    
  )

print(
  date_availability,
  n = Inf,
  width = Inf
)

# Inspect the original sources of collected dates.

print(
  disruption_raw %>%
    count(date_source, sort = TRUE)
)


# 11. Inspect duplicate and potentially truncated text -------

# Identify repeated text and potentially incomplete
# Facebook announcements.
#
# These are preliminary quality indicators only.
# No duplicate records are removed at this stage.

disruption_text_summary <- disruption_raw %>%
  summarise(
    
    total_records = n(),
    
    exact_duplicate_text = sum(
      duplicated(text) &
        !is.na(text) &
        str_trim(text) != "",
      na.rm = TRUE
    ),
    
    potentially_truncated = sum(
      str_detect(
        text,
        regex(
          "See more|Lihat seterusnya",
          ignore_case = TRUE
        )
      ),
      na.rm = TRUE
    ),
    
    minimum_length = min(
      nchar(text),
      na.rm = TRUE
    ),
    
    median_length = median(
      nchar(text),
      na.rm = TRUE
    ),
    
    maximum_length = max(
      nchar(text),
      na.rm = TRUE
    )
    
  )

print(
  disruption_text_summary,
  width = Inf
)


# 12. Export the combined raw dataset ------------------------

# Save the combined dataset as an intermediate RDS file.
#
# RDS preserves the original text, missing values,
# data types and generated record identifiers.
#
# The original JSON files remain unchanged.

disruption_output <- file.path(
  "01_data",
  "intermediate",
  "disruption_raw.rds"
)

saveRDS(
  disruption_raw,
  disruption_output
)

stopifnot(file.exists(disruption_output))


# 13. Save the ingestion audit -------------------------------

# Record the source file order, number of records and
# file checksums for subsequent reproducibility checks.

source_file_audit <- data.frame(
  
  file_order = seq_along(json_files),
  
  source_file = basename(json_files),
  
  records = sapply(disruption_list, nrow),
  
  md5_checksum = unname(
    tools::md5sum(json_files)
  ),
  
  row.names = NULL
  
)

# Store the ingestion quality summaries separately
# from the actual disruption dataset.

saveRDS(
  
  list(
    
    source_files = source_file_audit,
    
    collection_summary =
      disruption_collection_summary,
    
    missing_summary =
      missing_summary,
    
    date_availability =
      date_availability,
    
    text_summary =
      disruption_text_summary
    
  ),
  
  file.path(
    "03_outputs",
    "audit",
    "disruption_ingestion_audit.rds"
  )
  
)

message("Rapid KL disruption ingestion completed.")
message("Total collected records: ", nrow(disruption_raw))
message("Output saved to: ", disruption_output)
