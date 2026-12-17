
# ============================================================
# BIG DATA ANALYTICS GROUP PROJECT
# Script: 02_holiday_ingestion.R
# Purpose: Ingest, clean and aggregate public holiday data
# ============================================================


# 1. Load required packages ----------------------------------

# readxl imports Excel workbooks into R.
# dplyr performs data transformation and aggregation.
# tidyr handles missing values during preprocessing.

library(readxl)
library(dplyr)
library(tidyr)


# 2. Import public holiday dataset ---------------------------

# Locate the manually compiled public holiday workbook.

holiday_path <- file.path(
  "01_data",
  "manual",
  "PublicHoliday_Malaysia_2023_Nov2026.xlsx"
)

# Ensure that the input file exists before importing it.

stopifnot(file.exists(holiday_path))

# Import the Excel workbook without modifying the source file.

holidays_raw <- read_excel(holiday_path)

# Inspect the dimensions, column names and data types.

print(dim(holidays_raw))
print(names(holidays_raw))
glimpse(holidays_raw)


# 3. Clean and standardise holiday data ----------------------

# Retain the relevant holiday information for Klang Valley.
#
# Convert Yes/No regional indicators into binary values:
# 1 = Holiday applies to the region
# 0 = Holiday does not apply to the region

holidays_clean <- holidays_raw %>%
  transmute(
    date = as.Date(Date),
    holiday = trimws(Holiday),
    day = Day,
    type = Type,
    
    # Original public holiday indicators.
    
    holiday_kl = as.integer(
      `Wilayah Persekutuan Kuala Lumpur` == "Yes"
    ),
    
    holiday_putrajaya = as.integer(
      `Wilayah Persekutuan Putrajaya` == "Yes"
    ),
    
    holiday_selangor = as.integer(
      Selangor == "Yes"
    ),
    
    # Identify whether a replacement holiday exists.
    
    replacement = `Replacement Holiday` == "Yes",
    
    replacement_date = as.Date(
      `Replacement Holiday Date`
    ),
    
    # Regional applicability of replacement holidays.
    
    replacement_kl = as.integer(
      `Replacement Holiday Wilayah Persekutuan Kuala Lumpur` == "Yes"
    ),
    
    replacement_putrajaya = as.integer(
      `Replacement Holiday Wilayah Persekutuan Putrajaya` == "Yes"
    ),
    
    replacement_selangor = as.integer(
      `Replacement Holiday Selangor` == "Yes"
    )
  ) %>%
  
  # Retain the original treatment of missing replacement
  # indicators as zero. Replacement dates remain unchanged.
  
  mutate(
    across(
      c(
        replacement_kl,
        replacement_putrajaya,
        replacement_selangor
      ),
      ~ replace_na(.x, 0L)
    )
  )

# Check the cleaned dataset.

glimpse(holidays_clean)

# Ensure that declared replacement holidays have a date.
# Stop for manual review if any required date is missing.

stopifnot(
  !any(
    holidays_clean$replacement == TRUE &
      is.na(holidays_clean$replacement_date),
    na.rm = TRUE
  )
)


# 4. Extract original public holidays ------------------------

# Retain each original holiday date and its regional
# indicators. These records are not replacement holidays.

holidays_original <- holidays_clean %>%
  transmute(
    date,
    holiday,
    holiday_kl,
    holiday_putrajaya,
    holiday_selangor,
    is_replacement = 0L
  )


# 5. Extract replacement public holidays ---------------------

# Select holidays with a valid replacement date.
# Use the replacement date instead of the original date.
#
# Regional replacement indicators must be used because
# replacement holidays may differ between regions.

holidays_replacement <- holidays_clean %>%
  filter(
    replacement,
    !is.na(replacement_date)
  ) %>%
  transmute(
    date = replacement_date,
    
    # Distinguish replacement holidays in the holiday name.
    
    holiday = paste0(holiday, " (Replacement)"),
    
    holiday_kl = replacement_kl,
    holiday_putrajaya = replacement_putrajaya,
    holiday_selangor = replacement_selangor,
    is_replacement = 1L
  )


# 6. Combine original and replacement holidays ---------------

# Combine both datasets into a single holiday reference.
# Sort chronologically for easier inspection.

holidays_combined <- bind_rows(
  holidays_original,
  holidays_replacement
) %>%
  arrange(date)

# Check essential fields before aggregation.

stopifnot(
  !anyNA(holidays_combined),
  all(nzchar(holidays_combined$holiday))
)


# 7. Aggregate holidays by date -----------------------------

# Multiple holidays may occur on the same calendar date.
#
# Group records by date to ensure that the final dataset
# contains only one row per date.
#
# max() returns 1 when at least one holiday applies
# to the corresponding region on that date.

holidays_daily <- holidays_combined %>%
  group_by(date) %>%
  summarise(
    
    # Preserve all distinct holiday names on the same date.
    
    holiday_name = paste(
      unique(holiday),
      collapse = "; "
    ),
    
    # Identify regional holiday applicability.
    
    holiday_kl = max(holiday_kl),
    holiday_putrajaya = max(holiday_putrajaya),
    holiday_selangor = max(holiday_selangor),
    
    # Identify dates containing a replacement holiday.
    
    is_replacement = max(is_replacement),
    
    .groups = "drop"
  ) %>%
  arrange(date)


# 8. Validate the processed dataset --------------------------

# Identify all binary holiday indicator columns.

holiday_flags <- c(
  "holiday_kl",
  "holiday_putrajaya",
  "holiday_selangor",
  "is_replacement"
)

# Ensure that:
# - The dataset is not empty.
# - Each date appears only once.
# - No missing values remain.
# - All indicator values are either 0 or 1.
# - Dates fall within the intended study years.

stopifnot(
  nrow(holidays_daily) > 0,
  anyDuplicated(holidays_daily$date) == 0,
  !anyNA(holidays_daily),
  all(unlist(holidays_daily[holiday_flags]) %in% c(0, 1)),
  all(format(holidays_daily$date, "%Y") %in% 2023:2026)
)

# Display the dimensions and date range.

print(dim(holidays_daily))
print(range(holidays_daily$date))

# Count missing values by column.

print(colSums(is.na(holidays_daily)))

# Preview the processed dataset.

print(head(holidays_daily, 10))


# 9. Holiday coverage summary --------------------------------

# Count the number of distinct listed holiday dates per year.

holiday_year_summary <- holidays_daily %>%
  mutate(year = format(date, "%Y")) %>%
  count(year, name = "holiday_dates")

print(holiday_year_summary)

# Count the number of holiday dates applicable to each
# region and the number containing replacement holidays.

holiday_region_summary <- holidays_daily %>%
  summarise(
    kl = sum(holiday_kl),
    putrajaya = sum(holiday_putrajaya),
    selangor = sum(holiday_selangor),
    replacement_days = sum(is_replacement)
  )

print(holiday_region_summary)

# Inspect dates with different regional holiday indicators.

regional_differences <- holidays_daily %>%
  filter(
    holiday_kl != holiday_selangor |
      holiday_putrajaya != holiday_selangor |
      holiday_kl != holiday_putrajaya
  )

print(regional_differences, n = Inf)

# Inspect all dates containing replacement holidays.

print(
  holidays_daily %>%
    filter(is_replacement == 1),
  n = Inf
)


# 10. Export the processed holiday dataset -------------------

# Save the cleaned dataset separately from the original
# Excel workbook for subsequent data integration.

holiday_output <- file.path(
  "01_data",
  "processed",
  "public_holidays_cleaned_2023_2026.csv"
)

write.csv(
  holidays_daily,
  holiday_output,
  row.names = FALSE
)

# Verify that the output file was successfully created.

stopifnot(file.exists(holiday_output))

message("Public holiday preprocessing completed.")
message("Output saved to: ", holiday_output)
