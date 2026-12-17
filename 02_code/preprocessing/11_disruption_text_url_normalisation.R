
# ============================================================
# BIG DATA ANALYTICS GROUP PROJECT
# Script: 11_disruption_text_url_normalisation.R
# Purpose: Normalise disruption announcement text and URLs
# AI-assisted (ChatGPT), 6 December 2026
# ============================================================

library(dplyr)
library(stringr)
library(purrr)


# 1. Load date-normalised dataset ----------------------------

disruption_dated <- readRDS(
  "01_data/intermediate/disruption_date_normalized.rds"
)

# Check dataset completeness and record ID uniqueness.
stopifnot(
  nrow(disruption_dated) == 1566L,
  !anyNA(disruption_dated$record_id),
  anyDuplicated(disruption_dated$record_id) == 0L
)


# 2. Helper function ----------------------------------------

# Identify non-missing and non-empty values.
has_value <- function(x) {
  !is.na(x) & str_trim(x) != ""
}


# 3. Text normalisation -------------------------------------

normalize_post_text <- function(x) {
  
  # Remove invisible Unicode characters.
  x <- str_replace_all(
    x,
    "[\\u200B-\\u200D\\uFEFF\\u00AD\\u034F\\u2060]",
    ""
  )
  
  # Standardise whitespace.
  x <- str_squish(x)
  
  # Remove Facebook interface labels at the end of posts.
  x <- str_remove(
    x,
    regex(
      "\\s*(see more|see less|lihat seterusnya|lihat kurang|lihat sedikit|lihat lagi)\\s*$",
      ignore_case = TRUE
    )
  )
  
  # Convert to lowercase and replace empty text with NA.
  x <- str_to_lower(str_squish(x))
  x[!has_value(x)] <- NA_character_
  
  return(x)
}


# 4. Prepare analytical text --------------------------------

disruption_normalized <- disruption_dated %>%
  mutate(
    
    # Normalise original and manually verified text separately.
    original_text_normalized = normalize_post_text(original_text),
    verified_text_normalized = normalize_post_text(verified_full_text),
    
    # Prefer verified full text when available.
    analysis_text = coalesce(
      verified_text_normalized,
      original_text_normalized
    ),
    
    # Preserve the source of the selected text.
    analysis_text_source = case_when(
      has_value(verified_text_normalized) ~ "Verified full text",
      has_value(original_text_normalized) ~ "Original collected text",
      TRUE ~ "Missing"
    ),
    
    # Calculate analytical text length.
    analysis_text_length = str_length(analysis_text),
    
    # Compare both text sources when available.
    original_verified_text_match = case_when(
      has_value(original_text_normalized) &
        has_value(verified_text_normalized) ~
        original_text_normalized == verified_text_normalized,
      TRUE ~ NA
    )
  )


# 5. URL normalisation --------------------------------------

normalize_one_url <- function(x) {
  
  x <- str_trim(x)
  
  # Standardise Facebook domains.
  x <- str_replace(
    x,
    regex(
      "^https?://(?:www\\.|m\\.|mbasic\\.)?facebook\\.com(?=/|$)",
      ignore_case = TRUE
    ),
    "https://facebook.com"
  )
  
  # Separate and preserve URL fragments.
  fragment <- str_extract(x, "#.*$")
  base_url <- str_remove(x, "#.*$")
  
  # Separate the URL path and query parameters.
  url_parts <- str_split_fixed(base_url, fixed("?"), 2)
  
  path <- url_parts[1, 1]
  query <- url_parts[1, 2]
  
  # Remove known tracking parameters while retaining
  # parameters that may identify individual posts.
  if (nzchar(query)) {
    
    parameters <- str_split(query, fixed("&"))[[1]]
    
    parameters <- parameters[
      !str_detect(
        parameters,
        regex(
          "^(fbclid|mibextid|utm_[a-z_]+)=",
          ignore_case = TRUE
        )
      )
    ]
    
    # Reconstruct the URL using retained parameters.
    if (length(parameters) > 0L) {
      path <- paste0(path, "?", paste(parameters, collapse = "&"))
    }
  }
  
  # Restore the URL fragment when available.
  if (!is.na(fragment)) {
    path <- paste0(path, fragment)
  }
  
  return(path)
}


# 6. Extract multiple URLs ----------------------------------

# Preserve all distinct URLs when a verification field
# contains multiple candidate links.

normalize_url_cell <- function(x) {
  
  if (!has_value(x)) {
    return(character())
  }
  
  urls <- str_extract_all(
    x,
    "https?://[^\\s<>\"'|;,]+"
  )[[1]]
  
  urls <- map_chr(urls, normalize_one_url)
  
  return(unique(urls))
}


# 7. Prepare analytical URLs --------------------------------

disruption_normalized <- disruption_normalized %>%
  mutate(
    
    # Normalise original and manually verified URLs.
    original_urls_normalized = map(
      original_url,
      normalize_url_cell
    ),
    
    verified_urls_normalized = map(
      verified_url,
      normalize_url_cell
    ),
    
    # Count available URLs from each source.
    n_original_urls = lengths(original_urls_normalized),
    n_verified_urls = lengths(verified_urls_normalized),
    
    # Prefer verified URLs when available.
    analysis_urls = map2(
      verified_urls_normalized,
      original_urls_normalized,
      function(verified, original) {
        if (length(verified) > 0L) {
          verified
        } else {
          original
        }
      }
    ),
    
    n_analysis_urls = lengths(analysis_urls),
    
    # Preserve the source of the selected URLs.
    analysis_url_source = case_when(
      n_verified_urls > 0L ~ "Verified URL",
      n_original_urls > 0L ~ "Original URL",
      TRUE ~ "Missing"
    ),
    
    # Assign a single comparison URL only when unambiguous.
    analysis_url_single = map_chr(
      analysis_urls,
      function(x) {
        if (length(x) == 1L) {
          x[1]
        } else {
          NA_character_
        }
      }
    )
  )


# 8. Evaluate text availability -----------------------------

text_source_summary <- disruption_normalized %>%
  count(analysis_text_source, sort = TRUE)

text_recovery_audit <- disruption_normalized %>%
  summarise(
    total_records = n(),
    with_original_text = sum(has_value(original_text_normalized)),
    with_verified_text = sum(has_value(verified_text_normalized)),
    with_analysis_text = sum(has_value(analysis_text)),
    missing_analysis_text = sum(!has_value(analysis_text)),
    
    identical_original_verified = sum(
      original_verified_text_match,
      na.rm = TRUE
    ),
    
    different_original_verified = sum(
      !original_verified_text_match,
      na.rm = TRUE
    ),
    
    verified_text_longer = sum(
      str_length(verified_text_normalized) >
        str_length(original_text_normalized),
      na.rm = TRUE
    ),
    
    verified_text_shorter = sum(
      str_length(verified_text_normalized) <
        str_length(original_text_normalized),
      na.rm = TRUE
    ),
    
    unique_analysis_texts = n_distinct(
      analysis_text,
      na.rm = TRUE
    )
  )

print(text_source_summary)
print(text_recovery_audit, width = Inf)


# 9. Evaluate URL availability ------------------------------

url_source_summary <- disruption_normalized %>%
  count(analysis_url_source, sort = TRUE)

url_normalization_audit <- disruption_normalized %>%
  summarise(
    total_records = n(),
    with_original_url = sum(n_original_urls > 0L),
    with_verified_url = sum(n_verified_urls > 0L),
    with_analysis_url = sum(n_analysis_urls > 0L),
    single_url_records = sum(n_analysis_urls == 1L),
    multiple_url_records = sum(n_analysis_urls > 1L),
    missing_url_records = sum(n_analysis_urls == 0L),
    unique_single_urls = n_distinct(
      analysis_url_single,
      na.rm = TRUE
    )
  )

print(url_source_summary)
print(url_normalization_audit, width = Inf)


# 10. Identify records requiring further review -------------

# Retain records containing multiple candidate URLs.
multiple_url_review <- disruption_normalized %>%
  filter(n_analysis_urls > 1L) %>%
  mutate(
    url_display = map_chr(
      analysis_urls,
      ~ paste(.x, collapse = " | ")
    )
  ) %>%
  select(
    record_id,
    relevance_status,
    verification_status,
    n_post_dates,
    n_event_dates,
    n_analysis_urls,
    url_display
  )

# Identify records without usable analytical text.
missing_text_records <- disruption_normalized %>%
  filter(!has_value(analysis_text)) %>%
  select(
    record_id,
    relevance_status,
    verification_status,
    original_text,
    verified_full_text
  )


# 11. Validate data integrity -------------------------------

# Confirm that all records and original source fields
# remain unchanged after normalisation.

stopifnot(
  nrow(disruption_normalized) == 1566L,
  anyDuplicated(disruption_normalized$record_id) == 0L,
  
  identical(
    disruption_normalized$record_id,
    disruption_dated$record_id
  ),
  
  identical(
    disruption_normalized$original_text,
    disruption_dated$original_text
  ),
  
  identical(
    disruption_normalized$verified_full_text,
    disruption_dated$verified_full_text
  ),
  
  identical(
    disruption_normalized$original_url,
    disruption_dated$original_url
  ),
  
  identical(
    disruption_normalized$verified_url,
    disruption_dated$verified_url
  ),
  
  all(
    has_value(disruption_normalized$analysis_url_single) ==
      (disruption_normalized$n_analysis_urls == 1L)
  )
)

# Verify that URL normalisation preserves identifying parameters.
stopifnot(
  normalize_one_url(
    "https://www.facebook.com/posts/123?fbclid=test"
  ) == "https://facebook.com/posts/123",
  
  normalize_one_url(
    "https://m.facebook.com/story.php?story_fbid=123&id=456"
  ) == "https://facebook.com/story.php?story_fbid=123&id=456"
)


# 12. Save normalisation audit ------------------------------

saveRDS(
  list(
    text_source_summary = text_source_summary,
    text_recovery_audit = text_recovery_audit,
    url_source_summary = url_source_summary,
    url_normalization_audit = url_normalization_audit,
    multiple_url_review = multiple_url_review,
    missing_text_records = missing_text_records
  ),
  "03_outputs/audit/disruption_text_url_audit.rds"
)


# 13. Export normalised dataset -----------------------------

saveRDS(
  disruption_normalized,
  "01_data/intermediate/disruption_text_url_normalized.rds"
)

message("Disruption text and URL normalisation completed.")
message("Total records retained: ", nrow(disruption_normalized))
