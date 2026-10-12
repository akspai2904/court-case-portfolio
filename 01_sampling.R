# ============================================================
# COURT RESOLUTION ANALYTICS
# Data Preparation Pipeline
#
# Script 01: Reproducible Sampling
# ============================================================

# Purpose:
# 1. Identify annual district court case files (2010-2018)
# 2. Validate file availability and structure
# 3. Assess the source population by filing year
# 4. Create a reproducible analytical sample
# 5. Validate the resulting sample

# ------------------------------------------------------------
# 0.  Load the Packages
# ------------------------------------------------------------

library(readr)
library(dplyr)
library(purrr)
library(tibble)
library(stringr)
library(R.utils)


# ============================================================
# STEP 1 - VERIFY RAW CASE FILES R is just trying to see if all 
# files are available
# ============================================================

# ------------------------------------------------------------
# 1A. Locate annual case files
# ------------------------------------------------------------

case_files <- list.files(
  path = "data/raw/cases",
  pattern = "^cases_20(10|11|12|13|14|15|16|17|18)\\.csv$",
  full.names = TRUE
)

# Sort files chronologically
case_files <- sort(case_files)

# Display number of files found
cat(
  "Number of annual case files found:",
  length(case_files),
  "\n\n"
)

# Display file paths
print(case_files)

# Safety check: exactly 9 annual files should exist
stopifnot(length(case_files) == 9)

# ------------------------------------------------------------
# 1B. Inspect column structure of annual case files
# ------------------------------------------------------------

inspect_schema <- function(file) {
  
  # Read only 5 rows - NOT the full dataset
  sample_data <- read_csv(
    file,
    n_max = 5,
    show_col_types = FALSE,
    progress = FALSE
  )

  glimpse(sample_data)
  
  tibble(
    year = as.integer(
      str_extract(basename(file), "\\d{4}")
    ),
    file = basename(file),
    columns = ncol(sample_data),
    column_names = paste(
      names(sample_data),
      collapse = " | "
    )
  )
}

# Apply the schema inspection to all 9 annual files
schema_check <- map_dfr(
  case_files,
  inspect_schema
)

# Display results
print(schema_check)

# ------------------------------------------------------------
# 1C. Validate schema consistency across years
# ------------------------------------------------------------

schema_consistent <-
  length(unique(schema_check$column_names)) == 1

cat("\n========================================\n")
cat("SCHEMA CONSISTENCY CHECK\n")
cat("========================================\n")

if (schema_consistent) {
  
  cat(
    "PASSED: All annual case files have identical column names.\n"
  )
  
} else {
  
  cat(
    "WARNING: Annual case files do not have identical schemas.\n"
  )
}

# ============================================================
# STEP 2 - ASSESS SOURCE POPULATION
# ============================================================

# ------------------------------------------------------------
# 2A. Count records in each annual case file
# ------------------------------------------------------------

count_records <- function(file) {
  
  # Count lines in CSV
  total_lines <- R.utils::countLines(file)
  
  # Subtract one line for the header
  records <- total_lines - 1
  
  tibble(
    year = as.integer(
      str_extract(basename(file), "\\d{4}")
    ),
    file = basename(file),
    population_records = records
  )
}

population_by_year <- map_dfr(
  case_files,
  count_records
)

print(population_by_year)

total_population <- sum(
  population_by_year$population_records
)

cat(
  "Total records across 2010-2018:",
  format(total_population, big.mark = ","),
  "\n"
)

# ============================================================
# STEP 4 - ASSESS OUTCOME ELIGIBILITY
# ============================================================

# ------------------------------------------------------------
# 4A. Check availability and validity of target dates
# ------------------------------------------------------------

assess_eligibility <- function(file) {
  
  year_value <- as.integer(
    str_extract(basename(file), "\\d{4}")
  )
  
  cat("\nAssessing outcome eligibility for", year_value, "...\n")
  
  dates <- read_csv(
    file,
    col_select = c(date_of_filing, date_of_decision),
    show_col_types = FALSE,
    progress = FALSE
  )
  
  result <- dates %>%
    summarise(
      total_records = n(),
      
      missing_filing_date =
        sum(is.na(date_of_filing)),
      
      missing_decision_date =
        sum(is.na(date_of_decision)),
      
      both_dates_available =
        sum(
          !is.na(date_of_filing) &
            !is.na(date_of_decision)
        ),
      
      decision_before_filing =
        sum(
          !is.na(date_of_filing) &
            !is.na(date_of_decision) &
            date_of_decision < date_of_filing
        ),
      
      eligible_cases =
        sum(
          !is.na(date_of_filing) &
            !is.na(date_of_decision) &
            date_of_decision >= date_of_filing
        )
    ) %>%
    
    mutate(
      year = year_value,
      .before = 1
    )
  
  rm(dates)
  gc()
  
  result
}

eligibility_by_year <- map_dfr(
  case_files,
  assess_eligibility
)

print(eligibility_by_year,width = Inf)


## how many dates are available how many are not 
overall_eligibility <- eligibility_by_year %>%
  summarise(
    total_records = sum(total_records),
    missing_filing_date = sum(missing_filing_date),
    missing_decision_date = sum(missing_decision_date),
    both_dates_available = sum(both_dates_available),
    decision_before_filing = sum(decision_before_filing),
    eligible_cases = sum(eligible_cases)
  ) %>%
  mutate(
    eligible_pct = round(
      eligible_cases / total_records * 100,
      2
    ),
    missing_decision_pct = round(
      missing_decision_date / total_records * 100,
      2
    ),
    invalid_date_pct = round(
      decision_before_filing / total_records * 100,
      3
    )
  )

print(overall_eligibility, width = Inf)

## Data Missingness (decession date & filling dates)

eligibility_by_year %>%
  mutate(
    eligible_pct = round(
      eligible_cases / total_records * 100,
      2
    )
  ) %>%
  select(
    year,
    total_records,
    eligible_cases,
    eligible_pct
  ) %>%
  print(n = Inf)

## what other files are available in the data--> Raw folder

lookup_files <- list.files(
  path = "data/raw",
  pattern = "\\.csv$",
  recursive = TRUE,
  full.names = TRUE
)

lookup_files <- lookup_files[
  !str_detect(basename(lookup_files), "^cases_\\d{4}\\.csv$")
]

cat("Number of lookup/enrichment files found:",
    length(lookup_files), "\n\n")

print(lookup_files)

# ============================================================
# STEP 5A - INSPECT ACTS / SECTIONS ENRICHMENT FILE
# ============================================================

acts_sections_path <- "data/raw/acts_sections.csv"

# Read only a few rows to inspect structure
acts_sections_sample <- read_csv(
  acts_sections_path,
  n_max = 5,
  show_col_types = FALSE
)

cat("\nACTS / SECTIONS FILE STRUCTURE\n")
cat("==============================\n\n")

glimpse(acts_sections_sample)



cat("\nColumn names:\n\n")

cat(
  paste(
    names(acts_sections_sample),
    collapse = " | "
  ),
  "\n"
)

# ============================================================
# STEP 5B - INSPECT LOOKUP KEY FILES
# ============================================================

key_files <- list.files(
  path = "data/lookup/keys",
  pattern = "\\.csv$",
  full.names = TRUE
)

cat(
  "\nNumber of key files found:",
  length(key_files),
  "\n\n"
)

print(basename(key_files))





# Function to inspect each key file safely
inspect_key <- function(file) {
  
  sample_data <- read_csv(
    file,
    n_max = 5,
    show_col_types = FALSE,
    progress = FALSE
  )
  
  tibble(
    file = basename(file),
    variables = ncol(sample_data),
    column_names = paste(
      names(sample_data),
      collapse = " | "
    )
  )
}

key_schema <- map_dfr(
  key_files,
  inspect_key
)

print(
  key_schema,
  n = Inf,
  width = Inf
)


# ============================================================
# STEP 5C - INSPECT LOOKUP KEY VALUES
# ============================================================

for (file in key_files) {
  
  cat("\n\n========================================\n")
  cat(basename(file), "\n")
  cat("========================================\n")
  
  key_sample <- read_csv(
    file,
    n_max = 10,
    show_col_types = FALSE,
    progress = FALSE
  )
  
  print(key_sample)
}
# ============================================================
# STEP 6 - AUDIT CASE IDs BEFORE SAMPLING
# ============================================================

# ------------------------------------------------------------
# 6A. Check missing and duplicate ddl_case_id within each year
# ------------------------------------------------------------

audit_case_ids <- function(file) {
  
  year_value <- as.integer(
    str_extract(basename(file), "\\d{4}")
  )
  
  cat(
    "\nAuditing case IDs for",
    year_value,
    "...\n"
  )
  
  # Read only the case identifier column
  ids <- read_csv(
    file,
    col_select = ddl_case_id,
    col_types = cols(
      ddl_case_id = col_character()
    ),
    show_col_types = FALSE,
    progress = FALSE
  )
  
  result <- ids %>%
    summarise(
      total_records = n(),
      
      missing_case_ids =
        sum(is.na(ddl_case_id) | ddl_case_id == ""),
      
      unique_case_ids =
        n_distinct(
          ddl_case_id[
            !is.na(ddl_case_id) &
              ddl_case_id != ""
          ]
        ),
      
      duplicate_records =
        sum(
          duplicated(
            ddl_case_id[
              !is.na(ddl_case_id) &
                ddl_case_id != ""
            ]
          )
        )
    ) %>%
    mutate(
      year = year_value,
      .before = 1
    )
  
  # Remove temporary object before moving to next year
  rm(ids)
  gc()
  
  result
}

case_id_audit <- map_dfr(
  case_files,
  audit_case_ids
)

print(
  case_id_audit,
  n = Inf,
  width = Inf
)



# ------------------------------------------------------------
# 6B. Overall case-ID integrity summary
# ------------------------------------------------------------

case_id_summary <- case_id_audit %>%
  summarise(
    total_records =
      sum(total_records),
    
    missing_case_ids =
      sum(missing_case_ids),
    
    unique_ids_within_year =
      sum(unique_case_ids),
    
    duplicate_records_within_year =
      sum(duplicate_records)
  )

print(
  case_id_summary,
  width = Inf
)

# ============================================================
# STEP 6D - CHECK DUPLICATE CASE IDs ACROSS YEARS
# ============================================================

all_case_ids <- map_dfr(case_files, function(file) {
  
  read_csv(
    file,
    col_select = ddl_case_id,
    col_types = cols(
      ddl_case_id = col_character()
    ),
    show_col_types = FALSE,
    progress = FALSE
  ) %>%
    mutate(
      source_year = as.integer(
        str_extract(basename(file), "\\d{4}")
      )
    )
})

# Identify IDs appearing in more than one year
cross_year_duplicates <- all_case_ids %>%
  filter(!is.na(ddl_case_id), ddl_case_id != "") %>%
  group_by(ddl_case_id) %>%
  summarise(
    years_present = n_distinct(source_year),
    .groups = "drop"
  ) %>%
  filter(years_present > 1)

cat(
  "Case IDs appearing across multiple years:",
  format(nrow(cross_year_duplicates), big.mark = ","),
  "\n"
)


# ============================================================
# STEP 7 - DEFINE STRATIFIED SAMPLING PLAN
# ============================================================

# Target analytical sample size
TARGET_SAMPLE_SIZE <- 900000

# Fixed seed for reproducibility
SAMPLING_SEED <- 681 ## random sampling reproducible 

# ------------------------------------------------------------
# 7A. Calculate proportional allocation by filing year
# ------------------------------------------------------------

sampling_plan <- eligibility_by_year %>%
  select(
    year,
    total_records,
    eligible_cases
  ) %>%
  mutate(
    eligible_share =
      eligible_cases / sum(eligible_cases),
    
    target_sample =
      round(eligible_share * TARGET_SAMPLE_SIZE)
  )

print(
  sampling_plan,
  n = Inf,
  width = Inf
)


# ------------------------------------------------------------
# 7B. Validate sampling allocation
# ------------------------------------------------------------

allocated_sample <- sum(
  sampling_plan$target_sample
)

cat("\n========================================\n")
cat("STRATIFIED SAMPLING PLAN\n")
cat("========================================\n\n")

cat(
  "Eligible population:",
  format(
    sum(sampling_plan$eligible_cases),
    big.mark = ","
  ),
  "\n"
)

cat(
  "Target sample size:",
  format(
    TARGET_SAMPLE_SIZE,
    big.mark = ","
  ),
  "\n"
)

cat(
  "Allocated sample size:",
  format(
    allocated_sample,
    big.mark = ","
  ),
  "\n"
)

cat(
  "Allocation difference:",
  allocated_sample - TARGET_SAMPLE_SIZE,
  "\n"
)


# ============================================================
# STEP 8 - DRAW STRATIFIED RANDOM SAMPLE
# ============================================================

set.seed(SAMPLING_SEED)

sample_one_year <- function(file, year_value, sample_size) {
  
  cat("\n========================================\n")
  cat("Sampling filing year:", year_value, "\n")
  cat("Target sample:", format(sample_size, big.mark = ","), "\n")
  cat("========================================\n")
  
  # Read one annual file
  year_data <- read_csv(
    file,
    show_col_types = FALSE,
    progress = TRUE
  )
  
  cat(
    "Source records:",
    format(nrow(year_data), big.mark = ","),
    "\n"
  )
  
  # ----------------------------------------------------------
  # Apply the SAME eligibility definition used earlier
  # ----------------------------------------------------------
  
  eligible_data <- year_data %>%
    filter(
      !is.na(date_of_filing),
      !is.na(date_of_decision),
      date_of_decision >= date_of_filing
    )
  
  cat(
    "Eligible records:",
    format(nrow(eligible_data), big.mark = ","),
    "\n"
  )
  
  # ----------------------------------------------------------
  # Random sample without replacement
  # ----------------------------------------------------------
  
  sampled_data <- eligible_data %>%
    slice_sample(
      n = sample_size,
      replace = FALSE
    )
  
  cat(
    "Sampled records:",
    format(nrow(sampled_data), big.mark = ","),
    "\n"
  )
  
  # Release large temporary objects
  rm(year_data, eligible_data)
  gc()
  
  sampled_data
}


# ------------------------------------------------------------
# 8A. Test sampling function using 2010
# ------------------------------------------------------------

test_2010 <- sample_one_year(
  file = case_files[1],
  year_value = sampling_plan$year[1],
  sample_size = sampling_plan$target_sample[1]
)

##Verify

cat("\n2010 SAMPLE TEST\n")
cat("================\n")

cat(
  "Rows:",
  format(nrow(test_2010), big.mark = ","),
  "\n"
)

cat(
  "Unique ddl_case_id:",
  format(
    n_distinct(test_2010$ddl_case_id),
    big.mark = ","
  ),
  "\n"
)

cat(
  "Duplicate ddl_case_id:",
  sum(duplicated(test_2010$ddl_case_id)),
  "\n"
)

cat(
  "Missing ddl_case_id:",
  sum(
    is.na(test_2010$ddl_case_id) |
      test_2010$ddl_case_id == ""
  ),
  "\n"
)


# ------------------------------------------------------------
# 8B. Draw final stratified random sample
# ------------------------------------------------------------

# Reset seed immediately before final sampling
set.seed(SAMPLING_SEED)

sampled_years <- vector(
  "list",
  length(case_files)
)

for (i in seq_along(case_files)) {
  
  sampled_years[[i]] <- sample_one_year(
    file = case_files[i],
    year_value = sampling_plan$year[i],
    sample_size = sampling_plan$target_sample[i]
  )
}


# ------------------------------------------------------------
# 8C. Combine sampled strata
# ------------------------------------------------------------

analytical_sample <- bind_rows(
  sampled_years
)

cat("\n========================================\n")
cat("FINAL STRATIFIED SAMPLE\n")
cat("========================================\n")

cat(
  "Total rows:",
  format(
    nrow(analytical_sample),
    big.mark = ",",
    scientific = FALSE
  ),
  "\n"
)

cat(
  "Columns:",
  ncol(analytical_sample),
  "\n"
)





# ------------------------------------------------------------
# 8D. Validate sampled cases by filing year
# ------------------------------------------------------------

sample_by_year <- analytical_sample %>%
  count(year, name = "actual_sample") %>%
  left_join(
    sampling_plan %>%
      select(
        year,
        eligible_cases,
        eligible_share,
        target_sample
      ),
    by = "year"
  ) %>%
  mutate(
    difference =
      actual_sample - target_sample,
    
    actual_sample_share =
      actual_sample / sum(actual_sample)
  )

print(
  sample_by_year,
  n = Inf,
  width = Inf
)


# ------------------------------------------------------------
# 8E. Validate case identifiers in final sample
# ------------------------------------------------------------

sample_id_validation <- analytical_sample %>%
  summarise(
    total_rows = n(),
    
    missing_case_ids =
      sum(
        is.na(ddl_case_id) |
          ddl_case_id == ""
      ),
    
    unique_case_ids =
      n_distinct(
        ddl_case_id[
          !is.na(ddl_case_id) &
            ddl_case_id != ""
        ]
      ),
    
    duplicate_case_ids =
      sum(
        duplicated(
          ddl_case_id[
            !is.na(ddl_case_id) &
              ddl_case_id != ""
          ])
      )
  )

print(
  sample_id_validation,
  width = Inf
)



# ------------------------------------------------------------
# 8F. Revalidate outcome eligibility
# ------------------------------------------------------------

sample_eligibility_validation <- analytical_sample %>%
  summarise(
    missing_filing_date =
      sum(is.na(date_of_filing)),
    
    missing_decision_date =
      sum(is.na(date_of_decision)),
    
    decision_before_filing =
      sum(
        !is.na(date_of_filing) &
          !is.na(date_of_decision) &
          date_of_decision < date_of_filing
      ),
    
    valid_resolution_duration =
      sum(
        !is.na(date_of_filing) &
          !is.na(date_of_decision) &
          date_of_decision >= date_of_filing
      )
  )

print(
  sample_eligibility_validation,
  width = Inf
)




# ============================================================
# STEP 9 - SAMPLE COMPOSITION & DATA QUALITY AUDIT
# ============================================================

# ------------------------------------------------------------
# 9A. Audit state-code coverage in the analytical sample
# ------------------------------------------------------------

analytical_sample <- readRDS(
  "data/processed/court_cases_analysis_ready.rds"
)

state_coverage <- analytical_sample %>%
  count(state_code, name = "cases") %>%
  mutate(
    sample_share = cases / sum(cases),
    sample_pct = round(sample_share * 100, 2)
  ) %>%
  arrange(desc(cases))

cat("\n========================================\n")
cat("STATE-CODE COVERAGE AUDIT\n")
cat("========================================\n\n")

cat(
  "Total sampled cases:",
  format(
    nrow(analytical_sample),
    big.mark = ",",
    scientific = FALSE
  ),
  "\n"
)

cat(
  "Missing state codes:",
  sum(
    is.na(analytical_sample$state_code) |
      analytical_sample$state_code == ""
  ),
  "\n"
)

cat(
  "Unique non-missing state codes:",
  n_distinct(
    analytical_sample$state_code[
      !is.na(analytical_sample$state_code) &
        analytical_sample$state_code != ""
    ]
  ),
  "\n\n"
)

print(
  state_coverage,
  n = Inf,
  width = Inf
)


# ------------------------------------------------------------
# 9B. Audit case-type coverage
# ------------------------------------------------------------

analytical_sample <- readRDS(
  "data/processed/court_cases_analysis_ready.rds")

type_audit <- analytical_sample %>%
  summarise(
    total_cases = n(),
    
    missing_type =
      sum(is.na(type_name)),
    
    nonmissing_type =
      sum(!is.na(type_name)),
    
    unique_type_codes =
      n_distinct(
        type_name,
        na.rm = TRUE
      ),
    
    missing_type_pct =
      round(
        100 * sum(is.na(type_name)) / n(),
        2
      )
  )

cat("\n========================================\n")
cat("CASE-TYPE COVERAGE AUDIT\n")
cat("========================================\n\n")

print(
  type_audit,
  width = Inf
)




top_type_codes <- analytical_sample %>%
  count(
    type_name,
    name = "cases",
    sort = TRUE
  ) %>%
  mutate(
    sample_pct =
      round(
        100 * cases / sum(cases),
        2
      )
  ) %>%
  slice_head(n = 20)

cat("\nTOP 20 CASE-TYPE CODES\n\n")

print(
  top_type_codes,
  n = 20,
  width = Inf
)


# ------------------------------------------------------------
# 9C. Audit purpose and disposition coverage
# ------------------------------------------------------------

purpose_disp_audit <- analytical_sample %>%
  summarise(
    # Purpose
    missing_purpose =
      sum(is.na(purpose_name)),
    
    nonmissing_purpose =
      sum(!is.na(purpose_name)),
    
    unique_purpose_codes =
      n_distinct(purpose_name, na.rm = TRUE),
    
    missing_purpose_pct =
      100 * sum(is.na(purpose_name)) / n(),
    
    # Disposition
    missing_disposition =
      sum(is.na(disp_name)),
    
    nonmissing_disposition =
      sum(!is.na(disp_name)),
    
    unique_disposition_codes =
      n_distinct(disp_name, na.rm = TRUE),
    
    missing_disposition_pct =
      100 * sum(is.na(disp_name)) / n()
  )

cat("\n========================================\n")
cat("PURPOSE & DISPOSITION AUDIT\n")
cat("========================================\n\n")

print(
  purpose_disp_audit,
  width = Inf
)



# ------------------------------------------------------------
# 9D. Audit gender-related variables
# ------------------------------------------------------------

cat("\n========================================\n")
cat("GENDER VARIABLE AUDIT\n")
cat("========================================\n\n")

# Defendant gender
defendant_gender_audit <- analytical_sample %>%
  count(
    female_defendant,
    name = "cases",
    sort = TRUE
  ) %>%
  mutate(
    pct = round(100 * cases / nrow(analytical_sample), 2)
  )

cat("\nFEMALE_DEFENDANT\n")
print(
  defendant_gender_audit,
  n = Inf,
  width = Inf
)


# Petitioner gender
petitioner_gender_audit <- analytical_sample %>%
  count(
    female_petitioner,
    name = "cases",
    sort = TRUE
  ) %>%
  mutate(
    pct = round(100 * cases / nrow(analytical_sample), 2)
  )

cat("\nFEMALE_PETITIONER\n")
print(
  petitioner_gender_audit,
  n = Inf,
  width = Inf
)


# Defendant advocate gender
adv_def_gender_audit <- analytical_sample %>%
  count(
    female_adv_def,
    name = "cases",
    sort = TRUE
  ) %>%
  mutate(
    pct = round(100 * cases / nrow(analytical_sample), 2)
  )

cat("\nFEMALE_ADV_DEF\n")
print(
  adv_def_gender_audit,
  n = Inf,
  width = Inf
)


# Petitioner advocate gender
adv_pet_gender_audit <- analytical_sample %>%
  count(
    female_adv_pet,
    name = "cases",
    sort = TRUE
  ) %>%
  mutate(
    pct = round(100 * cases / nrow(analytical_sample), 2)
  )

cat("\nFEMALE_ADV_PET\n")
print(
  adv_pet_gender_audit,
  n = Inf,
  width = Inf
)




# ------------------------------------------------------------
# 9E. Audit judge and court identifiers
# ------------------------------------------------------------

judge_court_audit <- analytical_sample %>%
  summarise(
    
    # Judge position
    missing_judge_position =
      sum(
        is.na(judge_position) |
          trimws(judge_position) == ""
      ),
    
    unique_judge_positions =
      n_distinct(
        judge_position[
          !is.na(judge_position) &
            trimws(judge_position) != ""
        ]
      ),
    
    # State
    missing_state_code =
      sum(
        is.na(state_code) |
          state_code == ""
      ),
    
    # District
    missing_dist_code =
      sum(
        is.na(dist_code) |
          dist_code == ""
      ),
    
    # Court
    missing_court_no =
      sum(
        is.na(court_no) |
          court_no == ""
      ),
    
    # CINO
    missing_cino =
      sum(
        is.na(cino) |
          cino == ""
      )
  )

cat("\n========================================\n")
cat("JUDGE & COURT IDENTIFIER AUDIT\n")
cat("========================================\n\n")

print(
  judge_court_audit,
  width = Inf
)





judge_position_distribution <- analytical_sample %>%
  count(
    judge_position,
    name = "cases",
    sort = TRUE
  ) %>%
  mutate(
    pct = round(
      100 * cases / nrow(analytical_sample),
      2
    )
  )

cat("\nJUDGE POSITION DISTRIBUTION\n\n")

print(
  judge_position_distribution,
  n = 30,
  width = Inf
)




# ------------------------------------------------------------
# 9F. Audit listing-date variables
# ------------------------------------------------------------

listing_date_audit <- analytical_sample %>%
  summarise(
    
    # Missingness
    missing_first_list =
      sum(is.na(date_first_list)),
    
    missing_last_list =
      sum(is.na(date_last_list)),
    
    missing_next_list =
      sum(is.na(date_next_list)),
    
    # Missingness percentages
    missing_first_list_pct =
      round(100 * mean(is.na(date_first_list)), 2),
    
    missing_last_list_pct =
      round(100 * mean(is.na(date_last_list)), 2),
    
    missing_next_list_pct =
      round(100 * mean(is.na(date_next_list)), 2),
    
    # Chronology checks
    first_list_before_filing =
      sum(
        !is.na(date_first_list) &
          date_first_list < date_of_filing
      ),
    
    last_list_before_filing =
      sum(
        !is.na(date_last_list) &
          date_last_list < date_of_filing
      ),
    
    next_list_before_filing =
      sum(
        !is.na(date_next_list) &
          date_next_list < date_of_filing
      ),
    
    first_list_after_decision =
      sum(
        !is.na(date_first_list) &
          date_first_list > date_of_decision
      ),
    
    last_list_after_decision =
      sum(
        !is.na(date_last_list) &
          date_last_list > date_of_decision
      ),
    
    next_list_after_decision =
      sum(
        !is.na(date_next_list) &
          date_next_list > date_of_decision
      )
  )

cat("\n========================================\n")
cat("LISTING-DATE DATA QUALITY AUDIT\n")
cat("========================================\n\n")

print(
  listing_date_audit,
  width = Inf
)



# ------------------------------------------------------------
# 9G. Create and audit the dependent variable
# ------------------------------------------------------------

analytical_sample <- analytical_sample %>%
  mutate(
    duration_days = as.numeric(
      date_of_decision - date_of_filing
    )
  )

duration_audit <- analytical_sample %>%
  summarise(
    total_cases = n(),
    
    missing_duration =
      sum(is.na(duration_days)),
    
    negative_duration =
      sum(duration_days < 0, na.rm = TRUE),
    
    zero_day_cases =
      sum(duration_days == 0, na.rm = TRUE),
    
    minimum_days =
      min(duration_days, na.rm = TRUE),
    
    q1_days =
      quantile(duration_days, 0.25, na.rm = TRUE),
    
    median_days =
      median(duration_days, na.rm = TRUE),
    
    mean_days =
      mean(duration_days, na.rm = TRUE),
    
    q3_days =
      quantile(duration_days, 0.75, na.rm = TRUE),
    
    p95_days =
      quantile(duration_days, 0.95, na.rm = TRUE),
    
    p99_days =
      quantile(duration_days, 0.99, na.rm = TRUE),
    
    maximum_days =
      max(duration_days, na.rm = TRUE)
  )

cat("\n========================================\n")
cat("RESOLUTION-DURATION AUDIT\n")
cat("========================================\n\n")

print(
  duration_audit,
  width = Inf
)





# ------------------------------------------------------------
# 9H. Investigate extreme resolution durations
# ------------------------------------------------------------

extreme_duration_cases <- analytical_sample %>%
  arrange(desc(duration_days)) %>%
  select(
    ddl_case_id,
    year,
    state_code,
    dist_code,
    court_no,
    date_of_filing,
    date_of_decision,
    duration_days
  ) %>%
  slice_head(n = 25)

cat("\n========================================\n")
cat("TOP 25 LONGEST RESOLUTION DURATIONS\n")
cat("========================================\n\n")

print(
  extreme_duration_cases,
  n = 25,
  width = Inf
)

duration_threshold_audit <- analytical_sample %>%
  summarise(
    over_5_years =
      sum(duration_days > 5 * 365.25),
    
    over_10_years =
      sum(duration_days > 10 * 365.25),
    
    over_20_years =
      sum(duration_days > 20 * 365.25),
    
    over_50_years =
      sum(duration_days > 50 * 365.25),
    
    over_100_years =
      sum(duration_days > 100 * 365.25),
    
    over_200_years =
      sum(duration_days > 200 * 365.25),
    
    over_1000_years =
      sum(duration_days > 1000 * 365.25)
  )

cat("\n========================================\n")
cat("EXTREME-DURATION THRESHOLD AUDIT\n")
cat("========================================\n\n")

print(
  duration_threshold_audit,
  width = Inf
)

# ------------------------------------------------------------
# 9I. Audit suspicious decision years
# ------------------------------------------------------------

decision_year_audit <- analytical_sample %>%
  mutate(
    decision_year = as.integer(
      format(date_of_decision, "%Y")
    )
  ) %>%
  count(
    decision_year,
    name = "cases",
    sort = FALSE
  ) %>%
  arrange(decision_year)

cat("\n========================================\n")
cat("DECISION-YEAR AUDIT\n")
cat("========================================\n\n")

print(
  decision_year_audit,
  n = Inf,
  width = Inf
)

suspicious_decision_years <- analytical_sample %>%
  mutate(
    decision_year = as.integer(
      format(date_of_decision, "%Y")
    )
  ) %>%
  filter(
    decision_year < 1900 |
      decision_year > 2020
  ) %>%
  count(
    decision_year,
    name = "cases",
    sort = FALSE
  ) %>%
  arrange(decision_year)

cat("\nSUSPICIOUS DECISION YEARS\n\n")

print(
  suspicious_decision_years,
  n = Inf,
  width = Inf
)


# ------------------------------------------------------------
# 9J. Inspect cases with decision dates after 2020
# ------------------------------------------------------------

post_2020_cases <- analytical_sample %>%
  mutate(
    decision_year = as.integer(
      format(date_of_decision, "%Y")
    )
  ) %>%
  filter(decision_year > 2020) %>%
  select(
    ddl_case_id,
    year,
    state_code,
    dist_code,
    court_no,
    date_of_filing,
    date_of_decision,
    decision_year,
    duration_days
  ) %>%
  arrange(decision_year, date_of_decision)

cat("\n========================================\n")
cat("CASES WITH DECISION YEAR AFTER 2020\n")
cat("========================================\n\n")

print(
  post_2020_cases,
  n = Inf,
  width = Inf
)
# ------------------------------------------------------------
# 9K. Decision years beyond the filing-period endpoint
# ------------------------------------------------------------

late_decision_audit <- analytical_sample %>%
  mutate(
    decision_year = as.integer(
      format(date_of_decision, "%Y")
    )
  ) %>%
  filter(decision_year > 2018) %>%
  group_by(decision_year) %>%
  summarise(
    cases = n(),
    earliest_filing = min(date_of_filing),
    latest_filing = max(date_of_filing),
    min_duration_days = min(duration_days),
    max_duration_days = max(duration_days),
    .groups = "drop"
  ) %>%
  arrange(decision_year)

cat("\n========================================\n")
cat("DECISIONS AFTER 2018\n")
cat("========================================\n\n")

print(
  late_decision_audit,
  n = Inf,
  width = Inf
)

# ------------------------------------------------------------
# 9L. Audit extreme years across ALL date fields
# ------------------------------------------------------------

date_year_audit <- analytical_sample %>%
  summarise(
    filing_max_year =
      max(as.integer(format(date_of_filing, "%Y")),
          na.rm = TRUE),
    
    decision_max_year =
      max(as.integer(format(date_of_decision, "%Y")),
          na.rm = TRUE),
    
    first_list_max_year =
      max(as.integer(format(date_first_list, "%Y")),
          na.rm = TRUE),
    
    last_list_max_year =
      max(as.integer(format(date_last_list, "%Y")),
          na.rm = TRUE),
    
    next_list_max_year =
      max(as.integer(format(date_next_list, "%Y")),
          na.rm = TRUE)
  )

cat("\n========================================\n")
cat("MAXIMUM YEAR ACROSS DATE VARIABLES\n")
cat("========================================\n\n")

print(date_year_audit, width = Inf)

# ------------------------------------------------------------
# Count dates with years >= 2100
# ------------------------------------------------------------

extreme_date_audit <- analytical_sample %>%
  summarise(
    filing_2100_plus =
      sum(
        as.integer(format(date_of_filing, "%Y")) >= 2100,
        na.rm = TRUE
      ),
    
    decision_2100_plus =
      sum(
        as.integer(format(date_of_decision, "%Y")) >= 2100,
        na.rm = TRUE
      ),
    
    first_list_2100_plus =
      sum(
        as.integer(format(date_first_list, "%Y")) >= 2100,
        na.rm = TRUE
      ),
    
    last_list_2100_plus =
      sum(
        as.integer(format(date_last_list, "%Y")) >= 2100,
        na.rm = TRUE
      ),
    
    next_list_2100_plus =
      sum(
        as.integer(format(date_next_list, "%Y")) >= 2100,
        na.rm = TRUE
      )
  )

cat("\n========================================\n")
cat("DATES WITH YEAR >= 2100\n")
cat("========================================\n\n")

print(extreme_date_audit, width = Inf)

# ------------------------------------------------------------
# 9M. Flag clearly implausible decision dates
# ------------------------------------------------------------

analytical_sample <- analytical_sample %>%
  mutate(
    decision_year =
      as.integer(format(date_of_decision, "%Y")),
    
    invalid_decision_date =
      decision_year >= 2100
  )

invalid_decision_audit <- analytical_sample %>%
  summarise(
    total_cases = n(),
    
    invalid_decision_dates =
      sum(invalid_decision_date),
    
    invalid_decision_pct =
      round(
        100 * mean(invalid_decision_date),
        4
      )
  )

cat("\n========================================\n")
cat("INVALID DECISION DATE AUDIT\n")
cat("========================================\n\n")

print(
  invalid_decision_audit,
  width = Inf
)
# ------------------------------------------------------------
# Remove clearly implausible target dates
# ------------------------------------------------------------

analytical_sample <- analytical_sample %>%
  filter(!invalid_decision_date) %>%
  select(
    -invalid_decision_date,
    -decision_year
  )

cat(
  "\nCases remaining after target-date cleaning:",
  nrow(analytical_sample),
  "\n"
)


## Re-audit after removing invalid decision years

duration_audit_clean <- analytical_sample %>%
  summarise(
    total_cases = n(),
    
    missing_duration =
      sum(is.na(duration_days)),
    
    negative_duration =
      sum(duration_days < 0, na.rm = TRUE),
    
    zero_day_cases =
      sum(duration_days == 0, na.rm = TRUE),
    
    minimum_days =
      min(duration_days, na.rm = TRUE),
    
    q1_days =
      quantile(duration_days, 0.25, na.rm = TRUE),
    
    median_days =
      median(duration_days, na.rm = TRUE),
    
    mean_days =
      mean(duration_days, na.rm = TRUE),
    
    q3_days =
      quantile(duration_days, 0.75, na.rm = TRUE),
    
    p95_days =
      quantile(duration_days, 0.95, na.rm = TRUE),
    
    p99_days =
      quantile(duration_days, 0.99, na.rm = TRUE),
    
    maximum_days =
      max(duration_days, na.rm = TRUE)
  )

cat("\n========================================\n")
cat("CLEANED RESOLUTION-DURATION AUDIT\n")
cat("========================================\n\n")

print(
  duration_audit_clean,
  width = Inf
)

# ------------------------------------------------------------
# STEP 10A
# Validate the state lookup before joining
# ------------------------------------------------------------

state_key <- read_csv(
  "data/lookup/keys/cases_state_key.csv",
  show_col_types = FALSE
)

cat("\n========================================\n")
cat("STATE LOOKUP VALIDATION\n")
cat("========================================\n\n")

cat("Rows in state lookup:", nrow(state_key), "\n")

cat(
  "Unique year + state_code combinations:",
  state_key %>%
    distinct(year, state_code) %>%
    nrow(),
  "\n"
)

state_key_duplicates <- state_key %>%
  count(year, state_code, name = "records") %>%
  filter(records > 1) %>%
  arrange(desc(records))

cat(
  "Duplicate year + state_code keys:",
  nrow(state_key_duplicates),
  "\n\n"
)

print(
  state_key_duplicates,
  n = Inf,
  width = Inf
)

# ------------------------------------------------------------
# STEP 10A
# Validate the state lookup before joining
# ------------------------------------------------------------

state_key <- read_csv(
  "data/lookup/keys/cases_state_key.csv",
  show_col_types = FALSE
)

cat("\n========================================\n")
cat("STATE LOOKUP VALIDATION\n")
cat("========================================\n\n")

cat("Rows in state lookup:", nrow(state_key), "\n")

cat(
  "Unique year + state_code combinations:",
  state_key %>%
    distinct(year, state_code) %>%
    nrow(),
  "\n"
)

state_key_duplicates <- state_key %>%
  count(year, state_code, name = "records") %>%
  filter(records > 1) %>%
  arrange(desc(records))

cat(
  "Duplicate year + state_code keys:",
  nrow(state_key_duplicates),
  "\n\n"
)

print(
  state_key_duplicates,
  n = Inf,
  width = Inf
)

# ------------------------------------------------------------
# STEP 10B
# Join state names and validate the match
# ------------------------------------------------------------

rows_before_state_join <- nrow(analytical_sample)

analytical_sample <- analytical_sample %>%
  left_join(
    state_key %>%
      select(
        year,
        state_code,
        state_name
      ),
    by = c("year", "state_code")
  )

rows_after_state_join <- nrow(analytical_sample)

state_join_audit <- analytical_sample %>%
  summarise(
    total_cases = n(),
    
    matched_state =
      sum(!is.na(state_name) & trimws(state_name) != ""),
    
    unmatched_state =
      sum(is.na(state_name) | trimws(state_name) == ""),
    
    match_pct =
      round(
        100 * mean(!is.na(state_name) &
                     trimws(state_name) != ""),
        2
      )
  )

cat("\n========================================\n")
cat("STATE LOOKUP JOIN AUDIT\n")
cat("========================================\n\n")

cat("Rows before join:", rows_before_state_join, "\n")
cat("Rows after join: ", rows_after_state_join, "\n")
cat(
  "Row-count difference:",
  rows_after_state_join - rows_before_state_join,
  "\n\n"
)

print(
  state_join_audit,
  width = Inf
)


unmatched_state_codes <- analytical_sample %>%
  filter(
    is.na(state_name) |
      trimws(state_name) == ""
  ) %>%
  count(
    year,
    state_code,
    name = "cases",
    sort = TRUE
  )

cat("\nUNMATCHED STATE CODES\n\n")

print(
  unmatched_state_codes,
  n = Inf,
  width = Inf
)


# ------------------------------------------------------------
# STEP 10C
# Validate district lookup before joining
# ------------------------------------------------------------

district_key <- read_csv(
  "data/lookup/keys/cases_district_key.csv",
  show_col_types = FALSE
)

cat("\n========================================\n")
cat("DISTRICT LOOKUP VALIDATION\n")
cat("========================================\n\n")

cat(
  "Rows in district lookup:",
  nrow(district_key),
  "\n"
)

cat(
  "Unique year + state_code + dist_code combinations:",
  district_key %>%
    distinct(
      year,
      state_code,
      dist_code
    ) %>%
    nrow(),
  "\n"
)

district_key_duplicates <- district_key %>%
  count(
    year,
    state_code,
    dist_code,
    name = "records"
  ) %>%
  filter(records > 1) %>%
  arrange(desc(records))

cat(
  "Duplicate district lookup keys:",
  nrow(district_key_duplicates),
  "\n\n"
)

print(
  district_key_duplicates,
  n = Inf,
  width = Inf
)
# ------------------------------------------------------------
# STEP 10D
# Join district names and validate the match
# ------------------------------------------------------------

rows_before_district_join <- nrow(analytical_sample)

analytical_sample <- analytical_sample %>%
  left_join(
    district_key %>%
      select(
        year,
        state_code,
        dist_code,
        district_name
      ),
    by = c(
      "year",
      "state_code",
      "dist_code"
    )
  )

rows_after_district_join <- nrow(analytical_sample)

district_join_audit <- analytical_sample %>%
  summarise(
    total_cases = n(),
    
    matched_district =
      sum(
        !is.na(district_name) &
          trimws(district_name) != ""
      ),
    
    unmatched_district =
      sum(
        is.na(district_name) |
          trimws(district_name) == ""
      ),
    
    match_pct =
      round(
        100 * mean(
          !is.na(district_name) &
            trimws(district_name) != ""
        ),
        2
      )
  )

cat("\n========================================\n")
cat("DISTRICT LOOKUP JOIN AUDIT\n")
cat("========================================\n\n")

cat(
  "Rows before join:",
  rows_before_district_join,
  "\n"
)

cat(
  "Rows after join:",
  rows_after_district_join,
  "\n"
)

cat(
  "Row-count difference:",
  rows_after_district_join -
    rows_before_district_join,
  "\n\n"
)

print(
  district_join_audit,
  width = Inf
)

# ------------------------------------------------------------
# Identify unmatched district codes
# ------------------------------------------------------------

unmatched_district_codes <- analytical_sample %>%
  filter(
    is.na(district_name) |
      trimws(district_name) == ""
  ) %>%
  count(
    year,
    state_code,
    dist_code,
    name = "cases",
    sort = TRUE
  )

cat("\nUNMATCHED DISTRICT CODES\n\n")

print(
  unmatched_district_codes,
  n = Inf,
  width = Inf
)

# Number of lookup records available for each year
district_key_year_audit <- district_key %>%
  count(year, name = "lookup_rows") %>%
  arrange(year)

print(
  district_key_year_audit,
  n = Inf,
  width = Inf
)

# Compare years represented in the two datasets
cat("\nYears in analytical sample:\n")
print(sort(unique(analytical_sample$year)))

cat("\nYears in district lookup:\n")
print(sort(unique(district_key$year)))

# Inspect data types of joining columns
cat("\nSample column types:\n")
print(
  sapply(
    analytical_sample[c("year", "state_code", "dist_code")],
    class
  )
)

cat("\nLookup column types:\n")
print(
  sapply(
    district_key[c("year", "state_code", "dist_code")],
    class
  )
)
# Check whether district codes map to multiple district names
district_name_consistency <- district_key %>%
  group_by(state_code, dist_code) %>%
  summarise(
    number_of_names = n_distinct(district_name),
    district_names = paste(
      sort(unique(district_name)),
      collapse = " | "
    ),
    years_available = paste(
      sort(unique(year)),
      collapse = ", "
    ),
    .groups = "drop"
  ) %>%
  filter(number_of_names > 1)

cat(
  "District codes associated with multiple names:",
  nrow(district_name_consistency),
  "\n"
)

print(
  district_name_consistency,
  n = 20,
  width = Inf
)


# Create a reference lookup using 2010 records only
district_lookup_2010 <- district_key %>%
  filter(year == 2010) %>%
  select(
    state_code,
    dist_code,
    district_name
  )

# Check uniqueness
cat(
  "Duplicate state-district keys:",
  sum(
    duplicated(
      district_lookup_2010[c("state_code", "dist_code")]
    )
  ),
  "\n"
)

# Test matching without changing analytical_sample
district_2010_match_audit <- analytical_sample %>%
  left_join(
    district_lookup_2010 %>%
      mutate(district_lookup_match = TRUE) %>%
      select(state_code, dist_code, district_lookup_match),
    by = c("state_code", "dist_code")
  ) %>%
  summarise(
    total_cases = n(),
    matched_cases = sum(!is.na(district_lookup_match)),
    unmatched_cases = sum(is.na(district_lookup_match)),
    match_percentage = round(
      100 * matched_cases / total_cases,
      2
    )
  )

print(district_2010_match_audit)






# Identify unmatched district combinations
remaining_unmatched_districts <- analytical_sample %>%
  anti_join(
    district_lookup_2010,
    by = c("state_code", "dist_code")
  ) %>%
  count(
    year,
    state_code,
    dist_code,
    name = "cases",
    sort = TRUE
  )

print(
  remaining_unmatched_districts,
  n = Inf,
  width = Inf
)

# Confirm the total number of unmatched cases
cat(
  "\nTotal unmatched cases:",
  sum(remaining_unmatched_districts$cases),
  "\n"
)


# Preserve row count before joining
rows_before <- nrow(analytical_sample)

# Replace the earlier district-name enrichment
analytical_sample <- analytical_sample %>%
  select(-district_name) %>%
  left_join(
    district_lookup_2010,
    by = c("state_code", "dist_code")
  )

# Validate the result
district_join_final_audit <- analytical_sample %>%
  summarise(
    total_cases = n(),
    matched_cases = sum(!is.na(district_name)),
    unmatched_cases = sum(is.na(district_name)),
    match_percentage = round(
      100 * matched_cases / total_cases,
      4
    )
  )

print(district_join_final_audit)

cat(
  "Row count unchanged:",
  nrow(analytical_sample) == rows_before,
  "\n"
)


cat("Row count unchanged:",
    nrow(analytical_sample) == rows_before,
    "\n")

district_key %>%
  filter(year > 2010) %>%
  arrange(year, state_code, dist_code) %>%
  select(year, state_code, dist_code, district_name) %>%
  print



library(dplyr)

# Build the latest available mapping for each case year
district_lookup_by_year <- bind_rows(
  lapply(
    sort(unique(analytical_sample$year)),
    function(case_year) {
      
      district_key %>%
        filter(year <= case_year) %>%
        arrange(
          state_code,
          dist_code,
          desc(year)
        ) %>%
        distinct(
          state_code,
          dist_code,
          .keep_all = TRUE
        ) %>%
        transmute(
          year = case_year,
          state_code,
          dist_code,
          district_name
        )
    }
  )
)

# Verify mapping uniqueness
duplicate_keys <- district_lookup_by_year %>%
  count(year, state_code, dist_code) %>%
  filter(n > 1)

cat(
  "Duplicate lookup keys:",
  nrow(duplicate_keys),
  "\n"
)

# Test coverage without changing analytical_sample
district_complete_audit <- analytical_sample %>%
  select(year, state_code, dist_code) %>%
  left_join(
    district_lookup_by_year,
    by = c("year", "state_code", "dist_code")
  ) %>%
  summarise(
    total_cases = n(),
    matched_cases = sum(!is.na(district_name)),
    unmatched_cases = sum(is.na(district_name)),
    match_percentage = round(
      100 * matched_cases / total_cases,
      4
    )
  )

print(district_complete_audit)

# Preserve the current row count
rows_before <- nrow(analytical_sample)

# Replace the existing district_name column
analytical_sample <- analytical_sample %>%
  select(-any_of("district_name")) %>%
  left_join(
    district_lookup_by_year,
    by = c("year", "state_code", "dist_code")
  )

# Validate the final dataset
district_join_final_audit <- analytical_sample %>%
  summarise(
    total_cases = n(),
    matched_cases = sum(!is.na(district_name)),
    unmatched_cases = sum(is.na(district_name)),
    match_percentage = round(
      100 * matched_cases / total_cases,
      4
    )
  )

print(district_join_final_audit)

cat(
  "Row count unchanged:",
  nrow(analytical_sample) == rows_before,
  "\n"
)

cat(
  "Duplicate case IDs:",
  sum(duplicated(analytical_sample$ddl_case_id)),
  "\n"
)



library(dplyr)

district_join_final_audit <- analytical_sample %>%
  summarise(
    total_cases = n(),
    matched_cases = sum(!is.na(district_name)),
    unmatched_cases = sum(is.na(district_name)),
    match_percentage = round(
      100 * matched_cases / total_cases,
      4
    )
  )

print(district_join_final_audit)

cat(
  "Duplicate case IDs:",
  sum(duplicated(analytical_sample$ddl_case_id)),
  "\n"
)

cat(
  "Duplicate district lookup keys:",
  sum(duplicated(
    district_lookup_by_year[
      c("year", "state_code", "dist_code")
    ]
  )),
  "\n"
)







# Create checkpoint directories
dir.create("data/processed", recursive = TRUE, showWarnings = FALSE)
dir.create("data/audit", recursive = TRUE, showWarnings = FALSE)

# 1. Save the analytical dataset
saveRDS(
  analytical_sample,
  "data/processed/analytical_sample_checkpoint.rds"
)

# 2. Save district lookup
saveRDS(
  district_lookup_by_year,
  "data/processed/district_lookup_checkpoint.rds"
)

# 3. Save final district audit
saveRDS(
  district_join_final_audit,
  "data/audit/district_join_final_audit.rds"
)

# 4. Save other completed audit and sampling objects
# Only objects currently present in memory are included

checkpoint_names <- ls(
  envir = .GlobalEnv,
  pattern = "audit|summary|sampling|eligib|lookup|population"
)

checkpoint_names <- setdiff(
  checkpoint_names,
  c("analytical_sample")
)

checkpoint_objects <- mget(
  checkpoint_names,
  envir = .GlobalEnv
)

saveRDS(
  checkpoint_objects,
  "data/audit/completed_work_checkpoint.rds"
)

# 5. Save R console command history
try(
  savehistory("data/audit/session_history.Rhistory"),
  silent = TRUE
)

# 6. Verify files exist
checkpoint_files <- c(
  "data/processed/analytical_sample_checkpoint.rds",
  "data/processed/district_lookup_checkpoint.rds",
  "data/audit/district_join_final_audit.rds",
  "data/audit/completed_work_checkpoint.rds"
)

data.frame(
  file = checkpoint_files,
  exists = file.exists(checkpoint_files),
  size_MB = round(
    file.info(checkpoint_files)$size / 1024^2,
    2
  )
)


# Load checkpoints into temporary objects
restored_sample <- readRDS(
  "data/processed/analytical_sample_checkpoint.rds"
)

restored_lookup <- readRDS(
  "data/processed/district_lookup_checkpoint.rds"
)

restored_audit <- readRDS(
  "data/audit/district_join_final_audit.rds"
)

restored_work <- readRDS(
  "data/audit/completed_work_checkpoint.rds"
)

# Verify restored data
cat("Restored cases:", nrow(restored_sample), "\n")

cat(
  "Dataset identical:",
  identical(restored_sample, analytical_sample),
  "\n"
)

cat(
  "District lookup identical:",
  identical(restored_lookup, district_lookup_by_year),
  "\n"
)

cat(
  "Audit identical:",
  identical(restored_audit, district_join_final_audit),
  "\n"
)

cat(
  "Other saved objects:",
  length(restored_work),
  "\n"
)

# List other saved objects
print(names(restored_work))



##Final checkpoint verification
cat(
  "Dataset restored correctly:",
  identical(restored_sample, analytical_sample),
  "\n"
)

cat(
  "District lookup restored correctly:",
  identical(restored_lookup, district_lookup_by_year),
  "\n"
)

cat(
  "District audit restored correctly:",
  identical(restored_audit, district_join_final_audit),
  "\n"
)

cat(
  "Restored case count:",
  nrow(restored_sample),
  "\n"
)

cat(
  "Saved audit objects:",
  length(restored_work),
  "\n"
)


cat("Dataset identical:",
    identical(restored_sample, analytical_sample), "\n")

cat("District lookup identical:",
    identical(restored_lookup, district_lookup_by_year), "\n")

cat("District audit identical:",
    identical(restored_audit, district_join_final_audit), "\n")




##Inspect the Acts and Sections file
library(data.table)

# Locate the Acts and Sections file
acts_file <- "data/raw/acts_sections.csv"

# Check that the file exists
stopifnot(file.exists(acts_file))

# Read only the first 10 rows
acts_preview <- fread(
  acts_file,
  nrows = 10,
  showProgress = FALSE
)

# Display column names and data types
str(acts_preview)

# Display sample records
print(acts_preview)

# Display file size
cat(
  "\nFile size (GB):",
  round(file.info(acts_file)$size / 1024^3, 2),
  "\n"
)


##Check for multiple Acts and Sections per case

library(data.table)

# Read only case IDs from the Acts and Sections file
acts_ids <- fread(
  "data/raw/acts_sections.csv",
  select = "ddl_case_id",
  colClasses = "character",
  showProgress = TRUE
)

# Identify records belonging to our analytical sample
sample_ids <- analytical_sample$ddl_case_id

matched_acts_ids <- acts_ids[
  ddl_case_id %in% sample_ids
]

# Count Acts/Sections records per sampled case
acts_case_counts <- matched_acts_ids[
  , .N, by = ddl_case_id
]

# Summarize relationship
acts_relationship_audit <- data.table(
  total_sample_cases = length(sample_ids),
  cases_with_acts = nrow(acts_case_counts),
  cases_without_acts = length(sample_ids) - nrow(acts_case_counts),
  cases_with_multiple_records = sum(acts_case_counts$N > 1),
  maximum_records_per_case = max(acts_case_counts$N, 0L)
)

print(acts_relationship_audit)

# Free temporary memory
rm(acts_ids, matched_acts_ids)
gc()








# Restore analytical dataset
analytical_sample <- readRDS(
  "data/processed/analytical_sample_checkpoint.rds"
)

# Restore completed audit objects
restored_work <- readRDS(
  "data/audit/completed_work_checkpoint.rds"
)

list2env(restored_work, envir = .GlobalEnv)

# Verify restoration
cat("Total cases:", nrow(analytical_sample), "\n")

cat(
  "Matched district names:",
  sum(!is.na(analytical_sample$district_name)),
  "\n"
)

cat(
  "Restored supporting objects:",
  length(restored_work),
  "\n"
)







# Install DuckDB only if it is not already installed
if (!requireNamespace("duckdb", quietly = TRUE)) {
  install.packages("duckdb")
}

# Load required packages
library(DBI)
library(duckdb)

# Create a persistent DuckDB database
dir.create("data/processed", recursive = TRUE, showWarnings = FALSE)

con <- dbConnect(
  duckdb::duckdb(),
  dbdir = "data/processed/court_cases.duckdb"
)

# Verify connection
dbGetQuery(con, "SELECT 1 AS connection_test")








library(DBI)
library(duckdb)

# Limit DuckDB's memory usage
dbExecute(con, "SET memory_limit = '1GB'")

# Allow DuckDB to use disk space for large operations
dir.create(
  "data/processed/duckdb_temp",
  recursive = TRUE,
  showWarnings = FALSE
)

dbExecute(
  con,
  "SET temp_directory = 'data/processed/duckdb_temp'"
)

# Register sampled case IDs as a DuckDB table
sample_case_ids <- data.frame(
  ddl_case_id = as.character(analytical_sample$ddl_case_id)
)

dbWriteTable(
  con,
  "sample_case_ids",
  sample_case_ids,
  overwrite = TRUE
)

# Verify the table
dbGetQuery(
  con,
  "
  SELECT
    COUNT(*) AS total_sample_cases,
    COUNT(DISTINCT ddl_case_id) AS unique_case_ids
  FROM sample_case_ids
  "
)








library(DBI)

# Register the CSV as a DuckDB view
# This does not import the entire file into memory.

acts_path <- normalizePath(
  "data/raw/acts_sections.csv",
  winslash = "/",
  mustWork = TRUE
)

dbExecute(
  con,
  sprintf(
    "
    CREATE OR REPLACE VIEW acts_sections_raw AS
    SELECT
      ddl_case_id,
      act,
      section,
      bailable_ipc,
      number_sections_ipc,
      criminal
    FROM read_csv_auto(
      '%s',
      all_varchar = TRUE
    )
    ",
    acts_path
  )
)

# Count matching records for sampled cases
acts_relationship_audit <- dbGetQuery(
  con,
  "
  WITH case_counts AS (
    SELECT
      a.ddl_case_id,
      COUNT(*) AS record_count
    FROM acts_sections_raw a
    INNER JOIN sample_case_ids s
      ON a.ddl_case_id = s.ddl_case_id
    GROUP BY a.ddl_case_id
  )
  SELECT
    (SELECT COUNT(*) FROM sample_case_ids)
      AS total_sample_cases,

    COUNT(*) AS cases_with_acts,

    (SELECT COUNT(*) FROM sample_case_ids)
      - COUNT(*) AS cases_without_acts,

    COALESCE(
      SUM(CASE WHEN record_count > 1 THEN 1 ELSE 0 END),
      0
    ) AS cases_with_multiple_records,

    COALESCE(MAX(record_count), 0)
      AS maximum_records_per_case

  FROM case_counts
  "
)

print(acts_relationship_audit)


#Inspect the Act and Section lookup tables
library(data.table)

# Load the two small lookup tables
act_key <- fread(
  "data/lookup/keys/act_key.csv"
)

section_key <- fread(
  "data/lookup/keys/section_key.csv"
)

# Examine structure
cat("\nACT LOOKUP\n")
str(act_key)
print(head(act_key, 10))

cat("\nSECTION LOOKUP\n")
str(section_key)
print(head(section_key, 10))

# Check lookup sizes
cat("\nAct lookup rows:", nrow(act_key), "\n")
cat("Section lookup rows:", nrow(section_key), "\n")








#Validate lookup keys before joining
library(data.table)

# Check duplicate Act codes, excluding missing codes
act_duplicates <- act_key[
  !is.na(act),
  .N,
  by = act
][N > 1]

# Check duplicate Section codes, excluding missing codes
section_duplicates <- section_key[
  !is.na(section),
  .N,
  by = section
][N > 1]

# Check blank descriptions
act_blank <- act_key[
  is.na(act_s) | trimws(act_s) == "",
  .N
]

section_blank <- section_key[
  is.na(section_s) | trimws(section_s) == "",
  .N
]

# Display validation results
lookup_validation <- data.frame(
  lookup = c("Acts", "Sections"),
  total_rows = c(nrow(act_key), nrow(section_key)),
  duplicate_codes = c(
    nrow(act_duplicates),
    nrow(section_duplicates)
  ),
  blank_descriptions = c(
    act_blank,
    section_blank
  )
)

print(lookup_validation)







#Extract Acts and Sections for our sampled cases
library(DBI)

# Extract only Acts and Sections records for sampled cases
dbExecute(
  con,
  "
  CREATE OR REPLACE TABLE sample_acts_sections AS
  SELECT
    a.ddl_case_id,
    TRY_CAST(a.act AS INTEGER) AS act,
    TRY_CAST(a.section AS INTEGER) AS section,
    a.bailable_ipc,
    TRY_CAST(a.number_sections_ipc AS INTEGER)
      AS number_sections_ipc,
    TRY_CAST(a.criminal AS INTEGER) AS criminal
  FROM acts_sections_raw a
  INNER JOIN sample_case_ids s
    ON a.ddl_case_id = s.ddl_case_id
  "
)

# Verify extracted records
acts_extraction_audit <- dbGetQuery(
  con,
  "
  SELECT
    COUNT(*) AS extracted_records,
    COUNT(DISTINCT ddl_case_id) AS unique_cases,
    COUNT(*) - COUNT(DISTINCT ddl_case_id)
      AS duplicate_case_records
  FROM sample_acts_sections
  "
)

print(acts_extraction_audit)



#Join Act and Section lookup values
library(data.table)
library(DBI)

# 1. Retrieve extracted records from DuckDB
sample_acts <- as.data.table(
  dbReadTable(con, "sample_acts_sections")
)

# 2. Prepare Act lookup
act_lookup <- act_key[
  !is.na(act),
  .(act, act_name = act_s)
]

# 3. Prepare Section lookup
section_lookup <- section_key[
  !is.na(section),
  .(section, section_name = section_s)
]

# 4. Join Act descriptions
sample_acts <- merge(
  sample_acts,
  act_lookup,
  by = "act",
  all.x = TRUE,
  sort = FALSE
)

# 5. Join Section descriptions
sample_acts <- merge(
  sample_acts,
  section_lookup,
  by = "section",
  all.x = TRUE,
  sort = FALSE
)

# 6. Validate enrichment
acts_lookup_audit <- sample_acts[
  ,
  .(
    total_records = .N,
    act_codes_present = sum(!is.na(act)),
    act_names_matched = sum(!is.na(act_name) & trimws(act_name) != ""),
    section_codes_present = sum(!is.na(section)),
    section_names_matched = sum(
      !is.na(section_name) & trimws(section_name) != ""
    ),
    duplicate_case_ids = sum(duplicated(ddl_case_id))
  )
]

print(acts_lookup_audit)

#Join enriched Acts and Sections to the analytical dataset

library(dplyr)
library(data.table)

# Preserve current dataset dimensions
rows_before <- nrow(analytical_sample)

# Prepare enriched Acts and Sections data
acts_enriched <- as_tibble(sample_acts) %>%
  select(
    ddl_case_id,
    act,
    act_name,
    section,
    section_name,
    bailable_ipc,
    number_sections_ipc,
    criminal
  )

# Confirm uniqueness before joining
stopifnot(
  !anyDuplicated(acts_enriched$ddl_case_id)
)

# Join to analytical sample
analytical_sample <- analytical_sample %>%
  left_join(
    acts_enriched,
    by = "ddl_case_id",
    relationship = "many-to-one"
  )

# Validate final join
acts_final_join_audit <- analytical_sample %>%
  summarise(
    total_cases = n(),
    cases_with_acts_record = sum(
      ddl_case_id %in% acts_enriched$ddl_case_id
    ),
    cases_without_acts_record = sum(
      !(ddl_case_id %in% acts_enriched$ddl_case_id)
    ),
    act_names_available = sum(!is.na(act_name)),
    section_names_available = sum(!is.na(section_name)),
    duplicate_case_ids = sum(duplicated(ddl_case_id))
  )

print(acts_final_join_audit)

cat(
  "Row count unchanged:",
  nrow(analytical_sample) == rows_before,
  "\n"
)






#Save the updated analytical dataset

# Verify case IDs remain unique
duplicate_ids <- sum(
  duplicated(analytical_sample$ddl_case_id)
)

cat("Duplicate case IDs:", duplicate_ids, "\n")

# Stop if unexpected duplicates exist
stopifnot(
  nrow(analytical_sample) == 899987,
  duplicate_ids == 0
)

# Save updated analytical dataset
saveRDS(
  analytical_sample,
  "data/processed/analytical_sample_with_acts_sections.rds"
)

# Save Acts and Sections audit results
saveRDS(
  list(
    relationship_audit = acts_relationship_audit,
    extraction_audit = acts_extraction_audit,
    lookup_audit = acts_lookup_audit,
    final_join_audit = acts_final_join_audit
  ),
  "data/audit/acts_sections_enrichment_audit.rds"
)

# Verify checkpoint
checkpoint_path <- 
  "data/processed/analytical_sample_with_acts_sections.rds"

restored_sample <- readRDS(checkpoint_path)

cat(
  "Checkpoint identical:",
  identical(restored_sample, analytical_sample),
  "\n"
)

cat(
  "Saved cases:",
  nrow(restored_sample),
  "\n"
)

cat(
  "Checkpoint size (MB):",
  round(file.info(checkpoint_path)$size / 1024^2, 2),
  "\n"
)

rm(restored_sample)
gc()





cat(
  "Duplicate case IDs:",
  sum(duplicated(analytical_sample$ddl_case_id)),
  "\n"
)

cat(
  "Checkpoint identical:",
  identical(
    readRDS("data/processed/analytical_sample_with_acts_sections.rds"),
    analytical_sample
  ),
  "\n"
)

cat(
  "Total cases:",
  nrow(analytical_sample),
  "\n"
)

##Inspect the Court Lookup




library(data.table)

# Load court lookup
court_key <- fread(
  "data/lookup/keys/cases_court_key.csv",
  colClasses = "character"
)

# Inspect structure
cat("\nCOURT LOOKUP STRUCTURE\n")
str(court_key)

# Display first 10 records
cat("\nSAMPLE COURT LOOKUP RECORDS\n")
print(head(court_key, 10))

# Display lookup dimensions
cat("\nTotal rows:", nrow(court_key), "\n")
cat("Total columns:", ncol(court_key), "\n")

# Display column names
print(names(court_key))

##Validate the court lookup
library(dplyr)

# 1. Check court lookup coverage by year
court_year_audit <- court_key %>%
  count(year, name = "lookup_records") %>%
  arrange(year)

print(court_year_audit)

# 2. Check duplicate joining keys
court_duplicate_keys <- court_key %>%
  count(
    year,
    state_code,
    dist_code,
    court_no
  ) %>%
  filter(n > 1)

cat(
  "\nDuplicate court lookup keys:",
  nrow(court_duplicate_keys),
  "\n"
)

# 3. Check missing court names
cat(
  "Missing or blank court names:",
  sum(
    is.na(court_key$court_name) |
      trimws(court_key$court_name) == ""
  ),
  "\n"
)

# 4. Check lookup dimensions
cat(
  "Total court lookup records:",
  nrow(court_key),
  "\n"
)




# Check duplicate court lookup keys
court_duplicate_keys <- court_key %>%
  count(year, state_code, dist_code, court_no) %>%
  filter(n > 1)

cat("Duplicate court lookup keys:",
    nrow(court_duplicate_keys), "\n")

# Check missing court names
cat("Missing or blank court names:",
    sum(is.na(court_key$court_name) |
          trimws(court_key$court_name) == ""),
    "\n")

# Total records
cat("Total court lookup records:",
    nrow(court_key), "\n")



#Check court lookup coverage by year
library(dplyr)

court_year_audit <- court_key %>%
  count(year, name = "lookup_records") %>%
  arrange(year)

print(as.data.frame(court_year_audit))

##Test the court-name join


library(dplyr)

# Prepare court lookup with matching data types
court_lookup_clean <- court_key %>%
  mutate(
    year = as.integer(year),
    state_code = as.character(state_code),
    dist_code = as.character(dist_code),
    court_no = as.character(court_no)
  ) %>%
  select(
    year,
    state_code,
    dist_code,
    court_no,
    court_name
  )

# Test the join without modifying analytical_sample
court_join_test <- analytical_sample %>%
  select(
    ddl_case_id,
    year,
    state_code,
    dist_code,
    court_no
  ) %>%
  mutate(
    year = as.integer(year),
    state_code = as.character(state_code),
    dist_code = as.character(dist_code),
    court_no = as.character(court_no)
  ) %>%
  left_join(
    court_lookup_clean,
    by = c("year", "state_code", "dist_code", "court_no"),
    relationship = "many-to-one"
  )

# Calculate matching coverage
court_join_audit <- court_join_test %>%
  summarise(
    total_cases = n(),
    matched_courts = sum(!is.na(court_name)),
    unmatched_courts = sum(is.na(court_name)),
    match_percentage = round(
      100 * matched_courts / total_cases,
      4
    )
  )

print(court_join_audit)

cat(
  "Duplicate case IDs:",
  sum(duplicated(court_join_test$ddl_case_id)),
  "\n"
)

#Finalize the court lookup and save a checkpoint

library(dplyr)

# Preserve original row count
rows_before <- nrow(analytical_sample)

# Add court names to the analytical dataset
analytical_sample <- analytical_sample %>%
  select(-any_of("court_name")) %>%
  left_join(
    court_lookup_clean,
    by = c("year", "state_code", "dist_code", "court_no"),
    relationship = "many-to-one"
  )

# Validate the completed join
court_final_audit <- analytical_sample %>%
  summarise(
    total_cases = n(),
    matched_courts = sum(!is.na(court_name)),
    unmatched_courts = sum(is.na(court_name)),
    duplicate_case_ids = sum(duplicated(ddl_case_id))
  )

print(court_final_audit)

# Stop if validation fails
stopifnot(
  nrow(analytical_sample) == rows_before,
  sum(is.na(analytical_sample$court_name)) == 0,
  anyDuplicated(analytical_sample$ddl_case_id) == 0
)

# Save updated dataset
saveRDS(
  analytical_sample,
  "data/processed/analytical_sample_with_court.rds"
)

# Save court lookup audit
saveRDS(
  court_final_audit,
  "data/audit/court_final_audit.rds"
)

# Verify checkpoint
cat(
  "Checkpoint identical:",
  identical(
    readRDS("data/processed/analytical_sample_with_court.rds"),
    analytical_sample
  ),
  "\n"
)

cat("Total cases:", nrow(analytical_sample), "\n")


##Inspect the Case Type lookup
library(data.table)

# Load case type lookup
type_key <- fread(
  "data/lookup/keys/type_name_key.csv",
  colClasses = "character"
)

# Inspect structure
cat("\nCASE TYPE LOOKUP STRUCTURE\n")
str(type_key)

# Display sample records
cat("\nFIRST 10 RECORDS\n")
print(head(type_key, 10))

# Display dimensions
cat("\nTotal rows:", nrow(type_key), "\n")
cat("Total columns:", ncol(type_key), "\n")

# Display column names
print(names(type_key))

##Validate the Case Type lookup
library(dplyr)

# 1. Check lookup coverage by year
type_year_audit <- type_key %>%
  count(year, name = "lookup_records") %>%
  arrange(year)

print(as.data.frame(type_year_audit))

# 2. Check duplicate lookup keys
type_duplicate_keys <- type_key %>%
  count(year, type_name) %>%
  filter(n > 1)

cat(
  "Duplicate lookup keys:",
  nrow(type_duplicate_keys),
  "\n"
)

# 3. Check missing or blank descriptions
cat(
  "Missing or blank descriptions:",
  sum(
    is.na(type_key$type_name_s) |
      trimws(type_key$type_name_s) == ""
  ),
  "\n"
)

# 4. Check total lookup records
cat(
  "Total lookup records:",
  nrow(type_key),
  "\n"
)




##Test the Case Type join

library(dplyr)

# Prepare case type lookup
type_lookup_clean <- type_key %>%
  mutate(
    year = as.integer(year),
    type_name = as.character(type_name),
    type_name_s = na_if(trimws(type_name_s), "")
  ) %>%
  select(
    year,
    type_name,
    type_name_s
  )

# Test join without changing analytical_sample
type_join_test <- analytical_sample %>%
  select(
    ddl_case_id,
    year,
    type_name
  ) %>%
  mutate(
    year = as.integer(year),
    type_name = as.character(type_name)
  ) %>%
  left_join(
    type_lookup_clean,
    by = c("year", "type_name"),
    relationship = "many-to-one"
  )

# Calculate matching coverage
type_join_audit <- type_join_test %>%
  summarise(
    total_cases = n(),
    matched_types = sum(!is.na(type_name_s)),
    unmatched_types = sum(is.na(type_name_s)),
    match_percentage = round(
      100 * matched_types / total_cases,
      4
    ),
    duplicate_case_ids = sum(duplicated(ddl_case_id))
  )

print(as.data.frame(type_join_audit))



##Finalize Case Type enrichment and save checkpoint
library(dplyr)

# Preserve original row count
rows_before <- nrow(analytical_sample)

# Join using matching data types
analytical_sample <- analytical_sample %>%
  mutate(
    year = as.integer(year),
    type_name = as.character(type_name)
  ) %>%
  select(-any_of("type_name_s")) %>%
  left_join(
    type_lookup_clean,
    by = c("year", "type_name"),
    relationship = "many-to-one"
  )

# Validate the join
type_final_audit <- analytical_sample %>%
  summarise(
    total_cases = n(),
    matched_types = sum(!is.na(type_name_s)),
    unmatched_types = sum(is.na(type_name_s)),
    duplicate_case_ids = sum(duplicated(ddl_case_id))
  )

print(as.data.frame(type_final_audit))

# Verify results
stopifnot(
  nrow(analytical_sample) == rows_before,
  sum(!is.na(analytical_sample$type_name_s)) == 899986,
  anyDuplicated(analytical_sample$ddl_case_id) == 0
)

# Save checkpoint
saveRDS(
  analytical_sample,
  "data/processed/analytical_sample_with_case_type.rds"
)

saveRDS(
  type_final_audit,
  "data/audit/type_final_audit.rds"
)

# Verify checkpoint
cat(
  "Checkpoint identical:",
  identical(
    readRDS("data/processed/analytical_sample_with_case_type.rds"),
    analytical_sample
  ),
  "\n"
)

##Inspect the Purpose lookup
library(data.table)

# Load purpose lookup
purpose_key <- fread



##Inspect and validate the Purpose lookup

library(data.table)
library(dplyr)

# Load purpose lookup
purpose_key <- fread(
  "data/lookup/keys/purpose_name_key.csv",
  colClasses = "character"
)

# Inspect structure
cat("\nPURPOSE LOOKUP STRUCTURE\n")
str(purpose_key)

# Display first 10 records
print(head(purpose_key, 10))

# Display column names
print(names(purpose_key))

# Check total records
cat("Total lookup records:", nrow(purpose_key), "\n")

# Check data type of the case purpose column
cat(
  "Analytical sample purpose_name type:",
  class(analytical_sample$purpose_name),
  "\n"
)

##Validate the Purpose lookup

library(dplyr)

# Check coverage by year
purpose_year_audit <- purpose_key %>%
  count(year, name = "lookup_records") %>%
  arrange(year)

print(as.data.frame(purpose_year_audit))

# Check duplicate lookup keys
purpose_duplicate_keys <- purpose_key %>%
  count(year, purpose_name) %>%
  filter(n > 1)

cat(
  "Duplicate lookup keys:",
  nrow(purpose_duplicate_keys),
  "\n"
)

# Check blank descriptions
cat(
  "Missing or blank descriptions:",
  sum(
    is.na(purpose_key$purpose_name_s) |
      trimws(purpose_key$purpose_name_s) == ""
  ),
  "\n"
)

# Check missing purpose codes
cat(
  "Missing or blank purpose codes:",
  sum(
    is.na(purpose_key$purpose_name) |
      trimws(purpose_key$purpose_name) == ""
  ),
  "\n"
)


##Test the Purpose lookup join

library(dplyr)

# Prepare the purpose lookup
purpose_lookup_clean <- purpose_key %>%
  mutate(
    year = as.integer(year),
    purpose_name = na_if(trimws(purpose_name), ""),
    purpose_name_s = na_if(trimws(purpose_name_s), "")
  ) %>%
  filter(!is.na(purpose_name)) %>%
  select(
    year,
    purpose_name,
    purpose_name_s
  )

# Test the join
purpose_join_test <- analytical_sample %>%
  select(
    ddl_case_id,
    year,
    purpose_name
  ) %>%
  mutate(
    year = as.integer(year),
    purpose_name = as.character(purpose_name)
  ) %>%
  left_join(
    purpose_lookup_clean,
    by = c("year", "purpose_name"),
    relationship = "many-to-one"
  )

# Validate the results
purpose_join_audit <- purpose_join_test %>%
  summarise(
    total_cases = n(),
    matched_purposes = sum(!is.na(purpose_name_s)),
    unmatched_purposes = sum(is.na(purpose_name_s)),
    match_percentage = round(
      100 * matched_purposes / total_cases,
      4
    ),
    duplicate_case_ids = sum(duplicated(ddl_case_id))
  )

print(as.data.frame(purpose_join_audit))

##Finalize Purpose enrichment and save checkpoint

library(dplyr)

# Preserve original row count
rows_before <- nrow(analytical_sample)

# Add descriptive purpose values
analytical_sample <- analytical_sample %>%
  mutate(
    year = as.integer(year),
    purpose_name = as.character(purpose_name)
  ) %>%
  select(-any_of("purpose_name_s")) %>%
  left_join(
    purpose_lookup_clean,
    by = c("year", "purpose_name"),
    relationship = "many-to-one"
  )

# Validate the completed join
purpose_final_audit <- analytical_sample %>%
  summarise(
    total_cases = n(),
    matched_purposes = sum(!is.na(purpose_name_s)),
    unmatched_purposes = sum(is.na(purpose_name_s)),
    duplicate_case_ids = sum(duplicated(ddl_case_id))
  )

print(as.data.frame(purpose_final_audit))

# Stop if validation fails
stopifnot(
  nrow(analytical_sample) == rows_before,
  sum(!is.na(analytical_sample$purpose_name_s)) == 867661,
  anyDuplicated(analytical_sample$ddl_case_id) == 0
)

# Save updated dataset
saveRDS(
  analytical_sample,
  "data/processed/analytical_sample_with_purpose.rds"
)

# Save purpose audit
saveRDS(
  purpose_final_audit,
  "data/audit/purpose_final_audit.rds"
)

# Verify checkpoint
cat(
  "Checkpoint identical:",
  identical(
    readRDS("data/processed/analytical_sample_with_purpose.rds"),
    analytical_sample
  ),
  "\n"
)

cat("Total cases:", nrow(analytical_sample), "\n")

##Inspect the Disposition lookup



library(data.table)

# Load disposition lookup
disp_key <- fread(
  "data/lookup/keys/disp_name_key.csv",
  colClasses = "character"
)

# Inspect structure
cat("\nDISPOSITION LOOKUP STRUCTURE\n")
str(disp_key)

# Display first 10 records
cat("\nSAMPLE RECORDS\n")
print(head(disp_key, 10))

# Display column names
print(names(disp_key))

# Check total records
cat("Total lookup records:", nrow(disp_key), "\n")

# Check data type in analytical dataset
cat(
  "Analytical sample disp_name type:",
  class(analytical_sample$disp_name),
  "\n"
)


##Validate the Disposition lookup
library(dplyr)

# Check records by year
disp_year_audit <- disp_key %>%
  count(year, name = "lookup_records") %>%
  arrange(year)

print(as.data.frame(disp_year_audit))

# Check duplicate year + disposition combinations
disp_duplicate_keys <- disp_key %>%
  count(year, disp_name) %>%
  filter(n > 1)

cat(
  "Duplicate lookup keys:",
  nrow(disp_duplicate_keys),
  "\n"
)

# Check missing or blank descriptions
cat(
  "Missing or blank descriptions:",
  sum(
    is.na(disp_key$disp_name_s) |
      trimws(disp_key$disp_name_s) == ""
  ),
  "\n"
)

# Check missing or blank disposition codes
cat(
  "Missing or blank disposition codes:",
  sum(
    is.na(disp_key$disp_name) |
      trimws(disp_key$disp_name) == ""
  ),
  "\n"
)

##Test the Disposition lookup join

library(dplyr)

# Prepare disposition lookup
disp_lookup_clean <- disp_key %>%
  mutate(
    year = as.integer(year),
    disp_name = na_if(trimws(disp_name), ""),
    disp_name_s = na_if(trimws(disp_name_s), "")
  ) %>%
  filter(!is.na(disp_name)) %>%
  select(year, disp_name, disp_name_s)

# Confirm no duplicate lookup keys
stopifnot(
  nrow(disp_lookup_clean) ==
    nrow(distinct(disp_lookup_clean, year, disp_name))
)

cat(
  "Missing or blank disposition codes:",
  sum(is.na(disp_key$disp_name) |
        trimws(disp_key$disp_name) == ""),
  "\n"
)

# Test join without modifying analytical_sample
disp_join_test <- analytical_sample %>%
  select(ddl_case_id, year, disp_name) %>%
  mutate(
    year = as.integer(year),
    disp_name = as.character(disp_name)
  ) %>%
  left_join(
    disp_lookup_clean,
    by = c("year", "disp_name"),
    relationship = "many-to-one"
  )

# Audit join
disp_join_audit <- disp_join_test %>%
  summarise(
    total_cases = n(),
    matched_dispositions = sum(!is.na(disp_name_s)),
    unmatched_dispositions = sum(is.na(disp_name_s)),
    match_percentage = round(
      100 * matched_dispositions / total_cases, 4
    ),
    duplicate_case_ids = sum(duplicated(ddl_case_id))
  )

print(as.data.frame(disp_join_audit))


##Finalize Disposition enrichment and save checkpoint
library(dplyr)

# Preserve original row count
rows_before <- nrow(analytical_sample)

# Add descriptive disposition values
analytical_sample <- analytical_sample %>%
  mutate(
    year = as.integer(year),
    disp_name = as.character(disp_name)
  ) %>%
  select(-any_of("disp_name_s")) %>%
  left_join(
    disp_lookup_clean,
    by = c("year", "disp_name"),
    relationship = "many-to-one"
  )

# Validate completed join
disp_final_audit <- analytical_sample %>%
  summarise(
    total_cases = n(),
    matched_dispositions = sum(!is.na(disp_name_s)),
    unmatched_dispositions = sum(is.na(disp_name_s)),
    duplicate_case_ids = sum(duplicated(ddl_case_id))
  )

print(as.data.frame(disp_final_audit))

# Stop if validation fails
stopifnot(
  nrow(analytical_sample) == rows_before,
  nrow(analytical_sample) == 899987,
  sum(!is.na(analytical_sample$disp_name_s)) == 899987,
  anyDuplicated(analytical_sample$ddl_case_id) == 0
)

# Save enriched dataset
saveRDS(
  analytical_sample,
  "data/processed/analytical_sample_with_disposition.rds"
)

# Save audit
saveRDS(
  disp_final_audit,
  "data/audit/disposition_final_audit.rds"
)

# Verify saved checkpoint
cat(
  "Checkpoint identical:",
  identical(
    readRDS("data/processed/analytical_sample_with_disposition.rds"),
    analytical_sample
  ),
  "\n"
)

cat("Total cases:", nrow(analytical_sample), "\n")


##Inspect the Judge–Case lookup
library(data.table)

# Load judge-case lookup
judge_key <- fread(
  "data/lookup/keys/judge_case_merge_key.csv",
  colClasses = "character"
)

# Inspect structure
cat("\nJUDGE-CASE LOOKUP STRUCTURE\n")
str(judge_key)

# Display column names
cat("\nCOLUMN NAMES\n")
print(names(judge_key))

# Display first 10 records
cat("\nSAMPLE RECORDS\n")
print(head(judge_key, 10))

# Check total records
cat("\nTotal lookup records:", nrow(judge_key), "\n")

# Compare with analytical dataset
cat("Analytical sample cases:", nrow(analytical_sample), "\n")

##Run the Judge–Case validation

library(data.table)

cat("Unique judge lookup case IDs:",
    uniqueN(judge_key$ddl_case_id), "\n")

cat("Duplicate judge lookup case IDs:",
    nrow(judge_key) - uniqueN(judge_key$ddl_case_id), "\n")

cat("Missing filing judge IDs:",
    sum(is.na(judge_key$ddl_filing_judge_id) |
          trimws(judge_key$ddl_filing_judge_id) == ""), "\n")

cat("Missing decision judge IDs:",
    sum(is.na(judge_key$ddl_decision_judge_id) |
          trimws(judge_key$ddl_decision_judge_id) == ""), "\n")

cat("Analytical cases matched:",
    sum(analytical_sample$ddl_case_id %in% judge_key$ddl_case_id),
    "\n")

cat("Analytical cases unmatched:",
    sum(!(analytical_sample$ddl_case_id %in% judge_key$ddl_case_id)),
    "\n")

##Test the Judge–Case join


library(dplyr)

# Prepare judge lookup
judge_lookup_clean <- judge_key %>%
  as_tibble() %>%
  mutate(
    ddl_case_id = as.character(ddl_case_id),
    ddl_filing_judge_id = na_if(
      trimws(ddl_filing_judge_id), ""
    ),
    ddl_decision_judge_id = na_if(
      trimws(ddl_decision_judge_id), ""
    )
  )

# Test join
judge_join_test <- analytical_sample %>%
  select(ddl_case_id) %>%
  mutate(ddl_case_id = as.character(ddl_case_id)) %>%
  left_join(
    judge_lookup_clean,
    by = "ddl_case_id",
    relationship = "many-to-one"
  )

# Validate join
judge_join_audit <- judge_join_test %>%
  summarise(
    total_cases = n(),
    matched_filing_judge = sum(!is.na(ddl_filing_judge_id)),
    matched_decision_judge = sum(!is.na(ddl_decision_judge_id)),
    both_judges_available = sum(
      !is.na(ddl_filing_judge_id) &
        !is.na(ddl_decision_judge_id)
    ),
    duplicate_case_ids = sum(duplicated(ddl_case_id))
  )

print(as.data.frame(judge_join_audit))

##Finalize Judge enrichment and save checkpoint

library(dplyr)

# Preserve original row count
rows_before <- nrow(analytical_sample)

# Add judge identifiers
analytical_sample <- analytical_sample %>%
  mutate(
    ddl_case_id = as.character(ddl_case_id)
  ) %>%
  select(
    -any_of(c(
      "ddl_filing_judge_id",
      "ddl_decision_judge_id"
    ))
  ) %>%
  left_join(
    judge_lookup_clean,
    by = "ddl_case_id",
    relationship = "many-to-one"
  )

# Validate final join
judge_final_audit <- analytical_sample %>%
  summarise(
    total_cases = n(),
    filing_judge_available = sum(
      !is.na(ddl_filing_judge_id)
    ),
    decision_judge_available = sum(
      !is.na(ddl_decision_judge_id)
    ),
    both_judges_available = sum(
      !is.na(ddl_filing_judge_id) &
        !is.na(ddl_decision_judge_id)
    ),
    duplicate_case_ids = sum(duplicated(ddl_case_id))
  )

print(as.data.frame(judge_final_audit))

# Stop if validation fails
stopifnot(
  nrow(analytical_sample) == rows_before,
  nrow(analytical_sample) == 899987,
  sum(!is.na(analytical_sample$ddl_filing_judge_id)) == 117890,
  sum(!is.na(analytical_sample$ddl_decision_judge_id)) == 131125,
  anyDuplicated(analytical_sample$ddl_case_id) == 0
)

# Save checkpoint
saveRDS(
  analytical_sample,
  "data/processed/analytical_sample_with_judges.rds"
)

# Save audit
saveRDS(
  judge_final_audit,
  "data/audit/judge_final_audit.rds"
)

# Verify checkpoint
cat(
  "Checkpoint identical:",
  identical(
    readRDS("data/processed/analytical_sample_with_judges.rds"),
    analytical_sample
  ),
  "\n"
)

cat("Total cases:", nrow(analytical_sample), "\n")

##Final dataset validation
library(dplyr)
# 1. Dataset structure
cat("\n=== DATASET STRUCTURE ===\n")
cat("Total cases:", nrow(analytical_sample), "\n")
cat("Total columns:", ncol(analytical_sample), "\n")
cat("Unique case IDs:", n_distinct(analytical_sample$ddl_case_id), "\n")
cat("Duplicate case IDs:", sum(duplicated(analytical_sample$ddl_case_id)), "\n")

# 2. Resolution duration validation
cat("\n=== RESOLUTION DURATION ===\n")
cat("Missing durations:", sum(is.na(analytical_sample$duration_days)), "\n")
cat("Negative durations:", sum(
  analytical_sample$duration_days < 0,
  na.rm = TRUE
), "\n")
cat("Zero-day resolutions:", sum(
  analytical_sample$duration_days == 0,
  na.rm = TRUE
), "\n")

print(summary(analytical_sample$duration_days))

# 3. Enrichment coverage
cat("\n=== ENRICHMENT COVERAGE ===\n")

enrichment_columns <- c(
  "state_name",
  "district_name",
  "court_name",
  "act_name",
  "section_name",
  "type_name_s",
  "purpose_name_s",
  "disp_name_s",
  "ddl_filing_judge_id",
  "ddl_decision_judge_id"
)

coverage_audit <- data.frame(
  variable = enrichment_columns,
  available = sapply(
    enrichment_columns,
    function(x) {
      if (x %in% names(analytical_sample)) {
        sum(!is.na(analytical_sample[[x]]) &
              trimws(as.character(analytical_sample[[x]])) != "")
      } else {
        NA_integer_
      }
    }
  )
)

coverage_audit$coverage_pct <- round(
  100 * coverage_audit$available / nrow(analytical_sample),
  2
)

print(coverage_audit, row.names = FALSE)

# 4. Final integrity checks
stopifnot(
  nrow(analytical_sample) == 899987,
  anyDuplicated(analytical_sample$ddl_case_id) == 0,
  all(!is.na(analytical_sample$duration_days)),
  all(analytical_sample$duration_days >= 0)
)

cat("\nFINAL INTEGRITY CHECKS: PASSED\n")

##Create the consolidated analysis-ready dataset

library(dplyr)

# Define final output path
final_file <- "data/processed/court_cases_analysis_ready.rds"

# Save the complete enriched dataset
saveRDS(
  analytical_sample,
  final_file,
  compress = TRUE
)

# Reload the saved file
analysis_ready <- readRDS(final_file)

# Verify the saved dataset
stopifnot(
  identical(analysis_ready, analytical_sample),
  nrow(analysis_ready) == 899987,
  ncol(analysis_ready) == 35,
  anyDuplicated(analysis_ready$ddl_case_id) == 0,
  all(!is.na(analysis_ready$duration_days)),
  all(analysis_ready$duration_days >= 0)
)

# Display confirmation
cat("\n=== FINAL DATASET SAVED ===\n")
cat("File:", final_file, "\n")
cat("Total cases:", nrow(analysis_ready), "\n")
cat("Total columns:", ncol(analysis_ready), "\n")
cat(
  "File size (MB):",
  round(file.info(final_file)$size / 1024^2, 2),
  "\n"
)
cat("Validation: PASSED\n")







cat("Current working directory:\n")
print(getwd())

cat("\nQuarto configuration files:\n")
print(list.files(
  pattern = "^_quarto\\.yml$"
))

cat("\nExisting Quarto pages:\n")
print(list.files(
  pattern = "\\.qmd$"
))

cat("\nAvailable processed datasets:\n")
print(list.files(
  "data/processed",
  pattern = "\\.rds$"
))


cat("\n=== PROJECT LOCATION ===\n")
cat(getwd(), "\n")

cat("\n=== QUARTO CONFIGURATION ===\n")
print(list.files(
  pattern = "^_quarto\\.yml$"
))

cat("\n=== EXISTING QUARTO PAGES ===\n")
print(list.files(
  pattern = "\\.qmd$"
))

cat("\n=== QUARTO AVAILABILITY ===\n")
print(quarto::quarto_path())





# ============================================================
# CASE TYPE CLASSIFICATION - STEP 1
# Create a state-specific profile for all case types
# ============================================================

library(dplyr)

# Use the existing analysis-ready dataset
analysis_ready <- readRDS(
  "data/processed/court_cases_analysis_ready.rds"
)

# Helper: Return the most common non-missing value
most_common <- function(x) {
  
  x <- as.character(x)
  x <- x[!is.na(x) & trimws(x) != ""]
  
  if (length(x) == 0) {
    return(NA_character_)
  }
  
  names(sort(table(x), decreasing = TRUE))[1]
}

# Profile every state and case-type combination
case_type_profile <- analysis_ready |>
  group_by(state_name, type_name_s) |>
  summarise(
    cases = n(),
    
    median_days = median(duration_days, na.rm = TRUE),
    
    criminal_pct = if (all(is.na(criminal))) {
      NA_real_
    } else {
      round(100 * mean(criminal == 1, na.rm = TRUE), 1)
    },
    
    criminal_missing_pct = round(
      100 * mean(is.na(criminal)), 1
    ),
    
    top_act = most_common(act_name),
    
    top_court = most_common(court_name),
    
    .groups = "drop"
  ) |>
  arrange(desc(cases))

# Export the classification evidence profile
write.csv(
  case_type_profile,
  "data/processed/case_type_profile.csv",
  row.names = FALSE,
  na = ""
)

# Validation
cat("\n=== CASE TYPE PROFILE ===\n")

cat(
  "State-case-type combinations:",
  nrow(case_type_profile), "\n"
)

cat(
  "Unique case-type labels:",
  n_distinct(case_type_profile$type_name_s, na.rm = TRUE),
  "\n"
)

cat(
  "Total cases represented:",
  sum(case_type_profile$cases), "\n"
)

stopifnot(
  sum(case_type_profile$cases) == nrow(analysis_ready)
)

cat("Validation: PASSED\n")




# ============================================================
# CASE TYPE CLASSIFICATION - STEP 2A
# Create master classification dictionary
# ============================================================

library(dplyr)
library(readr)

# Load the state-specific case-type profile
case_type_profile <- read_csv(
  "data/processed/case_type_profile.csv",
  show_col_types = FALSE
)

# Create dictionary with classification fields
case_type_dictionary <- case_type_profile |>
  mutate(
    proposed_full_form = NA_character_,
    proposed_bucket = "Other / Unclassified",
    verification_status = "Unclassified",
    source = NA_character_,
    review_notes = NA_character_
  ) |>
  select(
    state_name,
    type_name_s,
    cases,
    criminal_pct,
    criminal_missing_pct,
    top_act,
    top_court,
    proposed_full_form,
    proposed_bucket,
    verification_status,
    source,
    review_notes
  )

# Export the dictionary
write_csv(
  case_type_dictionary,
  "data/processed/case_type_dictionary.csv",
  na = ""
)

# Validate completeness
stopifnot(
  nrow(case_type_dictionary) == nrow(case_type_profile),
  sum(case_type_dictionary$cases) ==
    sum(case_type_profile$cases)
)

cat("\n=== CASE TYPE DICTIONARY ===\n")

cat(
  "Dictionary entries:",
  nrow(case_type_dictionary), "\n"
)

cat(
  "Cases represented:",
  sum(case_type_dictionary$cases), "\n"
)

cat("Validation: PASSED\n")




# ============================================================
# CASE TYPE CLASSIFICATION - STEP 2B
# Classify explicit case-type names using text patterns
# ============================================================

library(dplyr)
library(stringr)
library(readr)

case_type_dictionary <- read_csv(
  "data/processed/case_type_dictionary.csv",
  show_col_types = FALSE
)

case_type_dictionary <- case_type_dictionary |>
  mutate(
    type_clean = str_squish(str_to_lower(
      coalesce(type_name_s, "")
    )),
    
    proposed_bucket = case_when(
      str_detect(
        type_clean,
        "\\bbail\\s+(application|petition|matter|case)\\b"
      ) ~ "Bail Applications",
      
      str_detect(
        type_clean,
        "\\bmotor\\s+accident\\s+claim"
      ) ~ "Motor Accident Claims",
      
      str_detect(
        type_clean,
        "\\b(divorce|matrimonial|family\\s+(suit|case|petition))\\b"
      ) ~ "Family / Matrimonial",
      
      str_detect(
        type_clean,
        "\\bexecution\\s+(petition|application|case|proceeding|suit)\\b"
      ) ~ "Execution Proceedings",
      
      str_detect(
        type_clean,
        "\\b(civil\\s+suit|original\\s+suit|money\\s+suit)\\b"
      ) ~ "Civil Suits",
      
      str_detect(
        type_clean,
        "\\b(criminal\\s+(case|trial)|criminal\\s+complaint)\\b"
      ) ~ "Criminal Trials and Cases",
      
      str_detect(
        type_clean,
        "\\b(appeal|revision)\\b"
      ) ~ "Appeals / Revisions",
      
      TRUE ~ "Other / Unclassified"
    ),
    
    proposed_full_form = if_else(
      proposed_bucket != "Other / Unclassified",
      type_name_s,
      NA_character_
    ),
    
    verification_status = if_else(
      proposed_bucket != "Other / Unclassified",
      "Provisional - text rule",
      "Unclassified"
    ),
    
    source = if_else(
      proposed_bucket != "Other / Unclassified",
      "Original case-type label",
      NA_character_
    ),
    
    review_notes = if_else(
      proposed_bucket != "Other / Unclassified",
      "Classification inferred from explicit wording; not externally verified",
      NA_character_
    )
  ) |>
  select(-type_clean)

# Save separately to preserve the original dictionary
write_csv(
  case_type_dictionary,
  "data/processed/case_type_dictionary_classified.csv",
  na = ""
)

# Check classification coverage
classification_summary <- case_type_dictionary |>
  group_by(proposed_bucket) |>
  summarise(
    dictionary_entries = n(),
    cases = sum(cases),
    .groups = "drop"
  ) |>
  mutate(
    case_pct = round(
      100 * cases / sum(cases), 2
    )
  ) |>
  arrange(desc(cases))

print(classification_summary, n = Inf)

stopifnot(
  nrow(case_type_dictionary) == 6701,
  sum(case_type_dictionary$cases) == 899987
)

cat("\nClassification validation: PASSED\n")




# ============================================================
# CASE TYPE CLASSIFICATION - STEP 2D
# Create state-specific abbreviation review sheet
# ============================================================

library(dplyr)
library(readr)

case_type_dictionary <- read_csv(
  "data/processed/case_type_dictionary_classified.csv",
  show_col_types = FALSE
)

# Find the 100 highest-volume unclassified labels
top_100_labels <- case_type_dictionary |>
  filter(proposed_bucket == "Other / Unclassified") |>
  group_by(type_name_s) |>
  summarise(
    total_cases = sum(cases),
    .groups = "drop"
  ) |>
  arrange(desc(total_cases)) |>
  slice_head(n = 100)

# Retain state-specific evidence for each label
abbreviation_review <- case_type_dictionary |>
  filter(proposed_bucket == "Other / Unclassified") |>
  inner_join(
    top_100_labels,
    by = "type_name_s"
  ) |>
  arrange(desc(total_cases), desc(cases)) |>
  mutate(
    proposed_full_form = NA_character_,
    proposed_bucket = "Other / Unclassified",
    verification_status = "Needs review",
    source = NA_character_,
    review_notes = NA_character_
  )

# Export for bulk classification
write_csv(
  abbreviation_review,
  "data/processed/abbreviation_review.csv",
  na = ""
)

cat("\n=== ABBREVIATION REVIEW ===\n")

cat(
  "State-specific entries:",
  nrow(abbreviation_review), "\n"
)

cat(
  "Cases represented:",
  sum(abbreviation_review$cases), "\n"
)

cat(
  "Percentage of full dataset:",
  round(
    100 * sum(abbreviation_review$cases) /
      sum(case_type_dictionary$cases),
    2
  ),
  "%\n"
)



# ============================================================
# CASE TYPE CLASSIFICATION - STEP 2E
# Apply initial state-specific abbreviation mappings
# ============================================================

library(dplyr)
library(readr)

case_type_dictionary <- read_csv(
  "data/processed/case_type_dictionary_classified.csv",
  show_col_types = FALSE
)

case_type_dictionary <- case_type_dictionary |>
  mutate(
    new_bucket = case_when(
      state_name == "Maharashtra" &
        type_name_s == "s.c.c." ~ "Criminal Trials and Cases",
      
      state_name == "Madhya Pradesh" &
        type_name_s == "rct" ~ "Criminal Trials and Cases",
      
      type_name_s %in% c(
        "cri. case",
        "reg. cri. case"
      ) ~ "Criminal Trials and Cases",
      
      type_name_s == "cri.bail appln." ~ "Bail Applications",
      
      TRUE ~ NA_character_
    ),
    
    new_status = case_when(
      state_name == "Maharashtra" &
        type_name_s == "s.c.c." ~
        "Source-supported - historical review pending",
      
      !is.na(new_bucket) ~ "Provisional - abbreviation",
      
      TRUE ~ NA_character_
    ),
    
    proposed_bucket = coalesce(new_bucket, proposed_bucket),
    
    verification_status = coalesce(
      new_status, verification_status
    )
  ) |>
  select(-new_bucket, -new_status)

write_csv(
  case_type_dictionary,
  "data/processed/case_type_dictionary_v2.csv",
  na = ""
)

# Measure updated coverage
case_type_dictionary |>
  group_by(proposed_bucket) |>
  summarise(
    cases = sum(cases),
    .groups = "drop"
  ) |>
  mutate(
    pct = round(100 * cases / sum(cases), 2)
  ) |>
  arrange(desc(cases)) |>
  print(n = Inf)






# ============================================================
# CASE TYPE CLASSIFICATION - STEP 2F
# Create reusable abbreviation mapping template
# ============================================================

library(dplyr)
library(readr)

abbreviation_review <- read_csv(
  "data/processed/abbreviation_review.csv",
  show_col_types = FALSE
)

abbreviation_mapping <- abbreviation_review |>
  transmute(
    state_name,
    type_name_s,
    cases,
    criminal_pct,
    criminal_missing_pct,
    top_act,
    top_court,
    
    proposed_full_form = NA_character_,
    proposed_bucket = "Other / Unclassified",
    verification_status = "Needs review",
    source = NA_character_,
    review_notes = NA_character_
  )

# Ensure each state-case-type combination is unique
stopifnot(
  !anyDuplicated(
    abbreviation_mapping[c("state_name", "type_name_s")]
  )
)

write_csv(
  abbreviation_mapping,
  "data/processed/abbreviation_mapping.csv",
  na = ""
)

cat("\n=== ABBREVIATION MAPPING TEMPLATE ===\n")
cat("Entries:", nrow(abbreviation_mapping), "\n")
cat("Cases represented:", sum(abbreviation_mapping$cases), "\n")




# ============================================================
# CASE TYPE CLASSIFICATION - STEP 2G
# Carry forward existing classifications into mapping
# ============================================================

library(dplyr)
library(readr)

abbreviation_mapping <- read_csv(
  "data/processed/abbreviation_mapping.csv",
  show_col_types = FALSE
)

classified_dictionary <- read_csv(
  "data/processed/case_type_dictionary_v2.csv",
  show_col_types = FALSE
)

# Extract mappings already classified in Step 2E
existing_mappings <- classified_dictionary |>
  filter(proposed_bucket != "Other / Unclassified") |>
  select(
    state_name,
    type_name_s,
    existing_full_form = proposed_full_form,
    existing_bucket = proposed_bucket,
    existing_status = verification_status,
    existing_source = source,
    existing_notes = review_notes
  )

# Preserve existing classifications
abbreviation_mapping <- abbreviation_mapping |>
  left_join(
    existing_mappings,
    by = c("state_name", "type_name_s"),
    relationship = "one-to-one"
  ) |>
  mutate(
    proposed_full_form = coalesce(
      existing_full_form, proposed_full_form
    ),
    proposed_bucket = coalesce(
      existing_bucket, proposed_bucket
    ),
    verification_status = coalesce(
      existing_status, verification_status
    ),
    source = coalesce(existing_source, source),
    review_notes = coalesce(existing_notes, review_notes)
  ) |>
  select(-starts_with("existing_"))

# Save updated mapping
write_csv(
  abbreviation_mapping,
  "data/processed/abbreviation_mapping_v2.csv",
  na = ""
)

# Check how many cases still need classification
abbreviation_mapping |>
  group_by(verification_status) |>
  summarise(
    entries = n(),
    cases = sum(cases),
    .groups = "drop"
  ) |>
  arrange(desc(cases)) |>
  print(n = Inf)

stopifnot(
  nrow(abbreviation_mapping) == 375,
  sum(abbreviation_mapping$cases) == 626273
)



# ============================================================
# CASE TYPE CLASSIFICATION - STEP 2H
# Generate abbreviation candidates for review
# ============================================================

library(dplyr)
library(readr)

abbreviation_mapping <- read_csv(
  "data/processed/abbreviation_mapping_v2.csv",
  show_col_types = FALSE
)

candidate_mappings <- abbreviation_mapping |>
  filter(verification_status == "Needs review") |>
  mutate(
    candidate_full_form = case_when(
      type_name_s == "o.s." ~ "Original Suit",
      type_name_s == "r.c.s." ~ "Regular Civil Suit",
      type_name_s == "m.v.c." ~ "Motor Vehicle Claim",
      type_name_s == "cr. reg. case" ~
        "Criminal Registered Case",
      TRUE ~ NA_character_
    ),
    
    candidate_bucket = case_when(
      type_name_s %in% c("o.s.", "r.c.s.") ~
        "Civil Suits",
      
      type_name_s == "m.v.c." ~
        "Motor Accident Claims",
      
      type_name_s == "cr. reg. case" ~
        "Criminal Trials and Cases",
      
      TRUE ~ NA_character_
    )
  ) |>
  filter(!is.na(candidate_bucket)) |>
  mutate(
    candidate_status = "Provisional - requires verification"
  )

write_csv(
  candidate_mappings,
  "data/processed/abbreviation_candidates.csv",
  na = ""
)

candidate_mappings |>
  group_by(type_name_s, candidate_bucket) |>
  summarise(
    states = n_distinct(state_name),
    cases = sum(cases),
    .groups = "drop"
  ) |>
  arrange(desc(cases)) |>
  print(n = Inf)

cat(
  "\nPotential additional cases:",
  sum(candidate_mappings$cases), "\n"
)




# ============================================================
# CASE TYPE CLASSIFICATION - STEP 2I
# Incorporate evidence-supported abbreviation mappings
# ============================================================

library(dplyr)
library(readr)

abbreviation_mapping <- read_csv(
  "data/processed/abbreviation_mapping_v2.csv",
  show_col_types = FALSE
)

abbreviation_mapping <- abbreviation_mapping |>
  mutate(
    new_full_form = case_when(
      verification_status == "Needs review" &
        type_name_s == "o.s." ~ "Original Suit",
      
      verification_status == "Needs review" &
        type_name_s == "r.c.s." ~ "Regular Civil Suit",
      
      verification_status == "Needs review" &
        type_name_s == "m.v.c." ~ "Motor Vehicle Claim",
      
      TRUE ~ NA_character_
    ),
    
    new_bucket = case_when(
      !is.na(new_full_form) &
        type_name_s %in% c("o.s.", "r.c.s.") ~
        "Civil Suits",
      
      !is.na(new_full_form) &
        type_name_s == "m.v.c." ~
        "Motor Accident Claims",
      
      TRUE ~ NA_character_
    ),
    
    proposed_full_form = coalesce(
      new_full_form, proposed_full_form
    ),
    
    proposed_bucket = coalesce(
      new_bucket, proposed_bucket
    ),
    
    verification_status = if_else(
      !is.na(new_bucket),
      "Evidence-supported - historical verification pending",
      verification_status
    ),
    
    review_notes = if_else(
      !is.na(new_bucket),
      "Consistent with state-specific legislation and court evidence; historical case-type definition not independently verified.",
      review_notes
    )
  ) |>
  select(-new_full_form, -new_bucket)

# Save updated mapping
write_csv(
  abbreviation_mapping,
  "data/processed/abbreviation_mapping_v3.csv",
  na = ""
)

# Review classification progress
abbreviation_mapping |>
  group_by(proposed_bucket) |>
  summarise(
    entries = n(),
    cases = sum(cases),
    .groups = "drop"
  ) |>
  mutate(
    pct = round(100 * cases / sum(cases), 2)
  ) |>
  arrange(desc(cases)) |>
  print(n = Inf)

cat(
  "\nCases still awaiting review:",
  sum(
    abbreviation_mapping$cases[
      abbreviation_mapping$verification_status == "Needs review"
    ]
  ),
  "\n"
)



# ============================================================
# CASE TYPE CLASSIFICATION - STEP 2J
# Review high-volume unresolved abbreviations by state
# ============================================================

library(dplyr)
library(readr)

abbreviation_mapping <- read_csv(
  "data/processed/abbreviation_mapping_v3.csv",
  show_col_types = FALSE
)

priority_types <- c("cc", "c.c.", "st", "os", "crl.misc.")

priority_review <- abbreviation_mapping |>
  filter(
    type_name_s %in% priority_types,
    verification_status == "Needs review"
  ) |>
  select(
    state_name,
    type_name_s,
    cases,
    criminal_pct,
    criminal_missing_pct,
    top_act,
    top_court
  ) |>
  arrange(
    factor(type_name_s, levels = priority_types),
    desc(cases)
  )

write_csv(
  priority_review,
  "data/processed/priority_abbreviation_review.csv",
  na = ""
)

print(priority_review, n = Inf, width = Inf)

cat("\nTotal cases under review:",
    sum(priority_review$cases), "\n")



# ============================================================
# CASE TYPE CLASSIFICATION - STEP 2K
# Combined review of five high-volume abbreviations
# ============================================================

library(dplyr)
library(readr)

abbreviation_mapping <- read_csv(
  "data/processed/abbreviation_mapping_v3.csv",
  show_col_types = FALSE
)

abbreviation_mapping <- abbreviation_mapping |>
  mutate(
    # Apply only evidence-supported mappings
    new_full_form = case_when(
      verification_status == "Needs review" &
        type_name_s == "os" ~ "Original Suit",
      
      verification_status == "Needs review" &
        type_name_s == "crl.misc." ~
        "Criminal Miscellaneous Proceedings",
      
      TRUE ~ NA_character_
    ),
    
    new_bucket = case_when(
      !is.na(new_full_form) &
        type_name_s == "os" ~ "Civil Suits",
      
      !is.na(new_full_form) &
        type_name_s == "crl.misc." ~
        "Criminal Miscellaneous Proceedings",
      
      TRUE ~ NA_character_
    ),
    
    proposed_full_form = coalesce(
      new_full_form, proposed_full_form
    ),
    
    proposed_bucket = coalesce(
      new_bucket, proposed_bucket
    ),
    
    verification_status = if_else(
      !is.na(new_bucket),
      "Evidence-supported - historical verification pending",
      verification_status
    ),
    
    review_notes = case_when(
      !is.na(new_bucket) & type_name_s == "os" ~
        "Civil legislation and court evidence; historical definition pending.",
      
      !is.na(new_bucket) & type_name_s == "crl.misc." ~
        "Criminal procedure and magistrate court evidence; not necessarily a criminal trial.",
      
      verification_status == "Needs review" &
        type_name_s %in% c("cc", "c.c.", "st") ~
        "High-volume abbreviation; state-specific definition requires verification.",
      
      TRUE ~ review_notes
    )
  ) |>
  select(-new_full_form, -new_bucket)

# Preserve the exact original number of mapping entries
stopifnot(nrow(abbreviation_mapping) == 375)

write_csv(
  abbreviation_mapping,
  "data/processed/abbreviation_mapping_v4.csv",
  na = ""
)

# Classification summary
abbreviation_mapping |>
  group_by(proposed_bucket) |>
  summarise(
    entries = n(),
    cases = sum(cases),
    .groups = "drop"
  ) |>
  mutate(
    pct = round(100 * cases / sum(cases), 2)
  ) |>
  arrange(desc(cases)) |>
  print(n = Inf)

cat(
  "\nCases still awaiting review:",
  sum(abbreviation_mapping$cases[
    abbreviation_mapping$verification_status == "Needs review"
  ]),
  "\n"
)


# ============================================================
# CASE TYPE CLASSIFICATION - STEP 2M
# Generate broader batch of classification candidates
# ============================================================

library(dplyr)
library(readr)

mapping <- read_csv(
  "data/processed/abbreviation_mapping_v4.csv",
  show_col_types = FALSE
)

batch_candidates <- mapping |>
  filter(verification_status == "Needs review") |>
  mutate(
    candidate_full_form = case_when(
      type_name_s == "ba" ~ "Bail Application",
      type_name_s == "anticipatory bail" ~ "Anticipatory Bail",
      type_name_s == "ep" ~ "Execution Petition",
      type_name_s %in% c("ex", "exe") ~ "Execution Proceedings",
      type_name_s == "mcop" ~ "Motor Accident Claims Original Petition",
      type_name_s == "cri.m.a." ~ "Criminal Miscellaneous Application",
      type_name_s %in% c("criminal misc", "criminal misc.") ~
        "Criminal Miscellaneous Proceedings",
      type_name_s == "civil m.a." ~ "Civil Miscellaneous Application",
      type_name_s == "cs" ~ "Civil Suit",
      TRUE ~ NA_character_
    ),
    
    candidate_bucket = case_when(
      type_name_s %in% c("ba", "anticipatory bail") ~
        "Bail Applications",
      type_name_s %in% c("ep", "ex", "exe") ~
        "Execution Proceedings",
      type_name_s == "mcop" ~
        "Motor Accident Claims",
      type_name_s %in% c(
        "cri.m.a.", "criminal misc", "criminal misc."
      ) ~ "Criminal Miscellaneous Proceedings",
      type_name_s == "civil m.a." ~
        "Civil Miscellaneous Proceedings",
      type_name_s == "cs" ~ "Civil Suits",
      TRUE ~ NA_character_
    )
  ) |>
  filter(!is.na(candidate_bucket)) |>
  mutate(
    candidate_status = "Provisional - batch review required"
  )

write_csv(
  batch_candidates,
  "data/processed/abbreviation_batch_candidates.csv",
  na = ""
)

batch_candidates |>
  group_by(type_name_s, candidate_bucket) |>
  summarise(
    states = n_distinct(state_name),
    cases = sum(cases),
    .groups = "drop"
  ) |>
  arrange(desc(cases)) |>
  print(n = Inf)

cat(
  "\nTotal candidate cases:",
  sum(batch_candidates$cases),
  "\n"
)


# ============================================================
# CASE TYPE CLASSIFICATION - STEP 2N
# Apply reviewed batch with state-specific exceptions
# ============================================================

library(dplyr)
library(readr)

# ------------------------------------------------------------
# 1. Load existing mapping and batch candidates
# ------------------------------------------------------------

mapping <- read_csv(
  "data/processed/abbreviation_mapping_v4.csv",
  show_col_types = FALSE
)

candidates <- read_csv(
  "data/processed/abbreviation_batch_candidates.csv",
  show_col_types = FALSE
)


# ------------------------------------------------------------
# 2. Define state-specific exceptions
# ------------------------------------------------------------

# These entries require further verification.
# They will remain unclassified.

exceptions <- tibble::tribble(
  ~state_name,     ~type_name_s,
  "West Bengal",   "cs",
  "Orissa",        "exe",
  "Chandigarh",    "ba"
)


# ------------------------------------------------------------
# 3. Prepare approved candidates
# ------------------------------------------------------------

approved_candidates <- candidates |>
  anti_join(
    exceptions,
    by = c("state_name", "type_name_s")
  ) |>
  select(
    state_name,
    type_name_s,
    cases,
    candidate_full_form,
    candidate_bucket
  )


# ------------------------------------------------------------
# 4. Validate candidate classifications
# ------------------------------------------------------------

# Ensure each state-case-type combination is unique

stopifnot(
  !anyDuplicated(
    approved_candidates[c("state_name", "type_name_s")]
  )
)

# Check the number of approved cases

approved_case_count <- sum(
  approved_candidates$cases,
  na.rm = TRUE
)

cat(
  "\nApproved candidate cases:",
  approved_case_count,
  "\n"
)

stopifnot(
  approved_case_count == 81126
)

# Remove cases before joining to avoid duplicate columns

approved_candidates <- approved_candidates |>
  select(-cases)


# ------------------------------------------------------------
# 5. Apply approved classifications
# ------------------------------------------------------------

mapping_v5 <- mapping |>
  left_join(
    approved_candidates,
    by = c("state_name", "type_name_s"),
    relationship = "one-to-one"
  ) |>
  mutate(
    apply_candidate =
      verification_status == "Needs review" &
      !is.na(candidate_bucket),
    
    proposed_full_form = if_else(
      apply_candidate,
      candidate_full_form,
      proposed_full_form
    ),
    
    proposed_bucket = if_else(
      apply_candidate,
      candidate_bucket,
      proposed_bucket
    ),
    
    verification_status = if_else(
      apply_candidate,
      "Evidence-supported - historical verification pending",
      verification_status
    ),
    
    review_notes = if_else(
      apply_candidate,
      paste(
        "Batch classification based on abbreviation,",
        "state-specific legislation and court evidence;",
        "historical definition not independently verified."
      ),
      review_notes
    )
  ) |>
  select(
    -candidate_full_form,
    -candidate_bucket,
    -apply_candidate
  )


# ------------------------------------------------------------
# 6. Validate the updated mapping
# ------------------------------------------------------------

# Confirm no rows were added or removed

stopifnot(
  nrow(mapping_v5) == nrow(mapping)
)

# Confirm the total number of cases remains unchanged

stopifnot(
  sum(mapping_v5$cases) == sum(mapping$cases)
)

# Confirm there are no duplicate state-case-type combinations

stopifnot(
  !anyDuplicated(
    mapping_v5[c("state_name", "type_name_s")]
  )
)

# Confirm that all approved classifications were applied

applied_cases <- mapping_v5 |>
  inner_join(
    candidates |>
      anti_join(
        exceptions,
        by = c("state_name", "type_name_s")
      ) |>
      select(state_name, type_name_s),
    by = c("state_name", "type_name_s")
  ) |>
  summarise(
    cases = sum(cases)
  ) |>
  pull(cases)

stopifnot(
  applied_cases == approved_case_count
)


# ------------------------------------------------------------
# 7. Save updated mapping
# ------------------------------------------------------------

write_csv(
  mapping_v5,
  "data/processed/abbreviation_mapping_v5.csv",
  na = ""
)

cat(
  "\nUpdated mapping saved successfully:",
  "data/processed/abbreviation_mapping_v5.csv",
  "\n"
)


# ------------------------------------------------------------
# 8. Classification summary
# ------------------------------------------------------------

classification_summary <- mapping_v5 |>
  group_by(proposed_bucket) |>
  summarise(
    entries = n(),
    cases = sum(cases),
    .groups = "drop"
  ) |>
  mutate(
    pct = round(
      100 * cases / sum(cases),
      2
    )
  ) |>
  arrange(desc(cases))

print(
  classification_summary,
  n = Inf
)


# ------------------------------------------------------------
# 9. Overall classification progress
# ------------------------------------------------------------

total_cases <- sum(mapping_v5$cases)

classified_cases <- sum(
  mapping_v5$cases[
    mapping_v5$proposed_bucket != "Other / Unclassified"
  ]
)

unclassified_cases <- sum(
  mapping_v5$cases[
    mapping_v5$proposed_bucket == "Other / Unclassified"
  ]
)

cat("\n========================================\n")
cat("STEP 2N - CLASSIFICATION PROGRESS\n")
cat("========================================\n")

cat("Total cases represented:", total_cases, "\n")

cat("Classified cases:", classified_cases, "\n")

cat("Unclassified cases:", unclassified_cases, "\n")

cat(
  "Classification coverage:",
  round(100 * classified_cases / total_cases, 2),
  "%\n"
)

cat("========================================\n")

# ============================================================
# CASE TYPE CLASSIFICATION - STEP 2O
# FINAL CONSOLIDATED ABBREVIATION MAPPING
# ============================================================

library(dplyr)
library(readr)
library(stringr)

# ------------------------------------------------------------
# 1. Load latest reviewed mapping
# ------------------------------------------------------------

mapping <- read_csv(
  "data/processed/abbreviation_mapping_v5.csv",
  show_col_types = FALSE
)

original_cases <- sum(mapping$cases)
original_rows <- nrow(mapping)

# ------------------------------------------------------------
# 2. Normalize labels for matching
# ------------------------------------------------------------

mapping <- mapping |>
  mutate(
    label_clean = str_squish(
      str_to_lower(type_name_s)
    )
  )

# ------------------------------------------------------------
# 3. Generate additional conservative classifications
# ------------------------------------------------------------

mapping <- mapping |>
  mutate(
    
    final_candidate_bucket = case_when(
      
      # Bail applications
      str_detect(
        label_clean,
        "\\bbail\\b|^b\\.a\\.$"
      ) ~ "Bail Applications",
      
      # Motor accident claims
      label_clean %in% c(
        "macp",
        "macc",
        "op mv",
        "m.a.c.p."
      ) ~ "Motor Accident Claims",
      
      # Family and matrimonial proceedings
      label_clean %in% c(
        "hma",
        "h.m.a."
      ) ~ "Family / Matrimonial",
      
      # Criminal miscellaneous proceedings
      str_detect(
        label_clean,
        "^cr\\. misc\\.|^criminal miscellaneous"
      ) ~ "Criminal Miscellaneous Proceedings",
      
      # Criminal complaints
      label_clean %in% c(
        "complaint cases",
        "complaint case",
        "cr. case complaint (p)"
      ) ~ "Criminal Complaints",
      
      # Traffic proceedings
      label_clean == "traffic" ~
        "Traffic / Motor Vehicle Cases",
      
      TRUE ~ NA_character_
    )
  )

# ------------------------------------------------------------
# 4. Preserve reviewed classifications
# ------------------------------------------------------------

mapping <- mapping |>
  mutate(
    
    newly_classified =
      proposed_bucket == "Other / Unclassified" &
      !is.na(final_candidate_bucket),
    
    proposed_bucket = if_else(
      newly_classified,
      final_candidate_bucket,
      proposed_bucket
    ),
    
    verification_status = if_else(
      newly_classified,
      "Provisional - text-based classification",
      verification_status
    ),
    
    review_notes = if_else(
      newly_classified,
      "Classified using explicit case-type wording; historical court-specific definition not independently verified.",
      review_notes
    )
  )

# ------------------------------------------------------------
# 5. Mark unresolved abbreviations explicitly
# ------------------------------------------------------------

mapping <- mapping |>
  mutate(
    verification_status = if_else(
      proposed_bucket == "Other / Unclassified",
      "Unresolved - insufficient evidence",
      verification_status
    )
  )

# ------------------------------------------------------------
# 6. Remove temporary columns
# ------------------------------------------------------------

final_mapping <- mapping |>
  select(
    -label_clean,
    -final_candidate_bucket,
    -newly_classified
  )

# ------------------------------------------------------------
# 7. Validate mapping integrity
# ------------------------------------------------------------

stopifnot(
  nrow(final_mapping) == original_rows,
  sum(final_mapping$cases) == original_cases,
  !anyDuplicated(
    final_mapping[c("state_name", "type_name_s")]
  )
)

# ------------------------------------------------------------
# 8. Save final abbreviation mapping
# ------------------------------------------------------------

write_csv(
  final_mapping,
  "data/processed/case_type_final_abbreviation_mapping.csv",
  na = ""
)

# ------------------------------------------------------------
# 9. Classification summary
# ------------------------------------------------------------

final_summary <- final_mapping |>
  group_by(proposed_bucket) |>
  summarise(
    entries = n(),
    cases = sum(cases),
    .groups = "drop"
  ) |>
  mutate(
    pct = round(
      100 * cases / sum(cases),
      2
    )
  ) |>
  arrange(desc(cases))

print(final_summary, n = Inf)

# ------------------------------------------------------------
# 10. Overall coverage
# ------------------------------------------------------------

classified_cases <- sum(
  final_mapping$cases[
    final_mapping$proposed_bucket != "Other / Unclassified"
  ]
)

unclassified_cases <- sum(
  final_mapping$cases[
    final_mapping$proposed_bucket == "Other / Unclassified"
  ]
)

cat("\n====================================\n")
cat("FINAL ABBREVIATION MAPPING SUMMARY\n")
cat("====================================\n")

cat("Total entries:", nrow(final_mapping), "\n")
cat("Total cases:", sum(final_mapping$cases), "\n")
cat("Classified cases:", classified_cases, "\n")
cat("Unclassified cases:", unclassified_cases, "\n")

cat(
  "Classification coverage:",
  round(
    100 * classified_cases / sum(final_mapping$cases),
    2
  ),
  "%\n"
)

cat("====================================\n")




# ============================================================
# STEP 2P - MERGE FINAL MAPPING INTO MASTER DICTIONARY
# ============================================================

library(dplyr)
library(readr)

# 1. Load master dictionary and final mapping

dictionary <- read_csv(
  "data/processed/case_type_dictionary_v2.csv",
  show_col_types = FALSE
)

mapping <- read_csv(
  "data/processed/case_type_final_abbreviation_mapping.csv",
  show_col_types = FALSE
)

# 2. Keep classified mapping entries only

mapping_classified <- mapping |>
  filter(proposed_bucket != "Other / Unclassified") |>
  select(
    state_name,
    type_name_s,
    map_full_form = proposed_full_form,
    map_bucket = proposed_bucket,
    map_status = verification_status,
    map_source = source,
    map_notes = review_notes
  )

# 3. Check for conflicting classifications

conflicts <- dictionary |>
  inner_join(
    mapping_classified,
    by = c("state_name", "type_name_s")
  ) |>
  filter(
    proposed_bucket != "Other / Unclassified",
    proposed_bucket != map_bucket
  )

cat("Conflicting classifications:", nrow(conflicts), "\n")

stopifnot(nrow(conflicts) == 0)

# 4. Merge mappings

dictionary_final <- dictionary |>
  left_join(
    mapping_classified,
    by = c("state_name", "type_name_s"),
    relationship = "one-to-one"
  ) |>
  mutate(
    use_mapping =
      proposed_bucket == "Other / Unclassified" &
      !is.na(map_bucket),
    
    proposed_full_form = if_else(
      use_mapping, map_full_form, proposed_full_form
    ),
    
    proposed_bucket = if_else(
      use_mapping, map_bucket, proposed_bucket
    ),
    
    verification_status = if_else(
      use_mapping, map_status, verification_status
    ),
    
    source = if_else(
      use_mapping, map_source, source
    ),
    
    review_notes = if_else(
      use_mapping, map_notes, review_notes
    )
  ) |>
  select(-starts_with("map_"), -use_mapping)

# 5. Validate integrity

stopifnot(
  nrow(dictionary_final) == nrow(dictionary),
  sum(dictionary_final$cases) == sum(dictionary$cases),
  !anyDuplicated(
    dictionary_final[c("state_name", "type_name_s")]
  )
)

# 6. Save final dictionary

write_csv(
  dictionary_final,
  "data/processed/case_type_dictionary_final.csv",
  na = ""
)

# 7. Classification coverage across entire dataset

dictionary_final |>
  group_by(proposed_bucket) |>
  summarise(
    cases = sum(cases),
    .groups = "drop"
  ) |>
  mutate(
    pct = round(100 * cases / sum(cases), 2)
  ) |>
  arrange(desc(cases)) |>
  print(n = Inf)