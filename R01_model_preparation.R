
# ============================================================
# OMIS 681 - MILESTONE 2
# Predicting Case Resolution Time in Indian District Courts
# ============================================================

# ============================================================
# 1. LOAD AND INSPECT CLEANED DATA
# ============================================================
#install.packages("tidymodels")
#install.packages("janitor")
library(tidyverse)
library(tidymodels)
library(janitor)

# Ensure checkpoint folder exists when script runs in a fresh project.
dir.create("data/checkpoints", recursive = TRUE, showWarnings = FALSE)

# Load original cleaned dataset
court_data <- readRDS(
  "data/processed/court_cases_gender_cleaned.rds"
)

# ============================================================
# MILESTONE 2 - STEP 3A
# Missing-value assessment for filing-time predictors
# ============================================================

# Candidate predictors from Milestone 1
candidate_predictors <- c(
  "year",
  "state_name",
  "district_name",
  "court_name",
  "judge_position",
  "type_name_s",
  "date_of_filing",
  "act_name",
  "section_name",
  "bailable_ipc",
  "number_sections_ipc",
  "criminal"
)

# Check that every selected column exists
setdiff(candidate_predictors, names(court_data))

# Select only the candidate predictor columns
predictor_data <- court_data |>
  select(all_of(candidate_predictors))

# Calculate missing values for each predictor
missing_summary <- predictor_data |>
  summarise(
    across(
      everything(),
      list(
        missing_count = ~sum(is.na(.x)),
        missing_pct = ~round(mean(is.na(.x)) * 100, 2)
      )
    )
  ) |>
  pivot_longer(
    cols = everything(),
    names_to = c("variable", ".value"),
    names_pattern = "^(.*)_(missing_count|missing_pct)$"
  ) |>
  arrange(desc(missing_pct))

# Display results
print(missing_summary, n = Inf)


# ============================================================
# MILESTONE 2 - STEP 3B
# Categorical cardinality assessment
# ============================================================

categorical_summary <- predictor_data |>
  select(where(~is.character(.x) || is.factor(.x))) |>
  summarise(
    across(
      everything(),
      ~n_distinct(.x, na.rm = TRUE)
    )
  ) |>
  pivot_longer(
    cols = everything(),
    names_to = "variable",
    values_to = "unique_categories"
  ) |>
  arrange(desc(unique_categories))

print(categorical_summary, n = Inf)

# ============================================================
# MILESTONE 2 - STEP 3C
# Verify predictor data types
# ============================================================

predictor_types <- tibble(
  variable = names(predictor_data),
  data_type = sapply(predictor_data, function(x) {
    paste(class(x), collapse = ", ")
  })
)

print(predictor_types, n = Inf)


# ============================================================
# MILESTONE 2 - STEP 3D
# Examine coded predictor values
# ============================================================

# Criminal classification
criminal_summary <- court_data |>
  count(criminal, name = "case_count") |>
  mutate(
    percentage = round(
      case_count / sum(case_count) * 100, 2
    )
  ) |>
  arrange(desc(case_count))

print(criminal_summary, n = Inf)


# Bailable IPC classification
bailable_summary <- court_data |>
  count(bailable_ipc, name = "case_count") |>
  mutate(
    percentage = round(
      case_count / sum(case_count) * 100, 2
    )
  ) |>
  arrange(desc(case_count))

print(bailable_summary, n = Inf)


# Number of IPC sections
ipc_sections_summary <- court_data |>
  summarise(
    non_missing = sum(!is.na(number_sections_ipc)),
    missing = sum(is.na(number_sections_ipc)),
    minimum = min(number_sections_ipc, na.rm = TRUE),
    median = median(number_sections_ipc, na.rm = TRUE),
    maximum = max(number_sections_ipc, na.rm = TRUE)
  )

print(ipc_sections_summary)
print(criminal_summary, n = Inf)
print(bailable_summary, n = Inf)


# ============================================================
# MILESTONE 2 - STEP 4A
# Inspect existing case-type dictionary
# ============================================================

case_type_dictionary <- readr::read_csv(
  "data/processed/case_type_dictionary_final.csv",
  show_col_types = FALSE
)

# Inspect dictionary structure
glimpse(case_type_dictionary)

# Display dictionary column names
names(case_type_dictionary)

# Check dictionary dimensions
dim(case_type_dictionary)


# ============================================================
# MILESTONE 2 - STEP 4B
# Validate case-type dictionary
# ============================================================

# 1. Check for duplicate join keys
duplicate_keys <- case_type_dictionary |>
  count(state_name, type_name_s) |>
  filter(n > 1)

print(duplicate_keys, n = Inf)


# 2. Review the proposed case-type buckets
bucket_summary <- case_type_dictionary |>
  count(proposed_bucket, sort = TRUE)

print(bucket_summary, n = Inf)


# 3. Check missing case-type classifications
classification_missing <- case_type_dictionary |>
  summarise(
    total_rows = n(),
    missing_buckets = sum(
      is.na(proposed_bucket) |
        trimws(proposed_bucket) == ""
    ),
    missing_full_forms = sum(
      is.na(proposed_full_form) |
        trimws(proposed_full_form) == ""
    )
  )

print(classification_missing)


# 4. Review classification verification status
verification_summary <- case_type_dictionary |>
  count(verification_status, sort = TRUE)

print(verification_summary, n = Inf)


# ============================================================
# MILESTONE 2 - STEP 4C
# Case-level classification coverage
# ============================================================

# Join existing dictionary to cleaned cases
case_type_coverage <- court_data |>
  left_join(
    case_type_dictionary |>
      select(
        state_name,
        type_name_s,
        proposed_bucket,
        verification_status
      ),
    by = c("state_name", "type_name_s"),
    relationship = "many-to-one"
  )

# Confirm that the join preserved all cases
nrow(court_data)
nrow(case_type_coverage)

# Calculate coverage by verification status
coverage_summary <- case_type_coverage |>
  mutate(
    verification_status = case_when(
      is.na(verification_status) ~ "Not matched",
      TRUE ~ verification_status
    )
  ) |>
  count(verification_status, name = "case_count") |>
  mutate(
    percentage = round(
      case_count / sum(case_count) * 100, 2
    )
  ) |>
  arrange(desc(case_count))

print(coverage_summary, n = Inf)

# Calculate coverage by proposed bucket
case_bucket_summary <- case_type_coverage |>
  mutate(
    proposed_bucket = case_when(
      is.na(proposed_bucket) |
        trimws(proposed_bucket) == "" ~
        "Other / Unclassified",
      TRUE ~ proposed_bucket
    )
  ) |>
  count(proposed_bucket, name = "case_count") |>
  mutate(
    percentage = round(
      case_count / sum(case_count) * 100, 2
    )
  ) |>
  arrange(desc(case_count))

print(case_bucket_summary, n = Inf)


nrow(court_data)
nrow(case_type_coverage)

print(coverage_summary, n = Inf)



# ============================================================
# MILESTONE 2 - STEP 4D
# Create case-type grouping feature
# ============================================================

# Verify that the dictionary join preserved all cases
stopifnot(
  nrow(case_type_coverage) == nrow(court_data),
  nrow(case_type_coverage) == 899987
)

# Create a modeling dataset with the grouped case type
modeling_data <- case_type_coverage |>
  mutate(
    case_type_group = case_when(
      is.na(proposed_bucket) |
        trimws(proposed_bucket) == "" ~
        "Other / Unclassified",
      TRUE ~ proposed_bucket
    )
  )

# Verify the new feature
modeling_data |>
  count(case_type_group, sort = TRUE) |>
  print(n = Inf)

# Confirm that the number of cases is unchanged
dim(modeling_data)


# ============================================================
# MILESTONE 2 - STEP 4E
# Filing-date feature engineering
# ============================================================

modeling_data <- modeling_data |>
  mutate(
    filing_month = factor(
      lubridate::month(date_of_filing),
      levels = 1:12,
      labels = month.abb
    ),

    filing_quarter = factor(
      paste0(
        "Q",
        lubridate::quarter(date_of_filing)
      ),
      levels = paste0("Q", 1:4)
    ),

    filing_weekday = factor(
      lubridate::wday(
        date_of_filing,
        week_start = 1
      ),
      levels = 1:7,
      labels = c(
        "Monday", "Tuesday", "Wednesday",
        "Thursday", "Friday", "Saturday", "Sunday"
      )
    )
  )

# Validate the new features
modeling_data |>
  summarise(
    total_cases = n(),
    missing_month = sum(is.na(filing_month)),
    missing_quarter = sum(is.na(filing_quarter)),
    missing_weekday = sum(is.na(filing_weekday))
  )

# Examine filing-month distribution
modeling_data |>
  count(filing_month, sort = FALSE) |>
  print(n = Inf)

# Confirm updated dimensions
dim(modeling_data)


# ============================================================
# MILESTONE 2 - STEP 4F
# Validate filing-date features
# ============================================================

date_feature_validation <- modeling_data |>
  summarise(
    total_cases = n(),
    missing_month = sum(is.na(filing_month)),
    missing_quarter = sum(is.na(filing_quarter)),
    missing_weekday = sum(is.na(filing_weekday)),
    year_mismatch = sum(
      year != lubridate::year(date_of_filing),
      na.rm = TRUE
    ),
    unique_months = n_distinct(filing_month),
    unique_quarters = n_distinct(filing_quarter),
    unique_weekdays = n_distinct(filing_weekday)
  )

print(date_feature_validation)


# ============================================================
# MILESTONE 2 - STEP 4G
# Geographic identifier validation
# ============================================================

# Count district names appearing in multiple states
district_name_check <- modeling_data |>
  distinct(state_name, district_name) |>
  count(district_name, name = "number_of_states") |>
  filter(number_of_states > 1) |>
  arrange(desc(number_of_states))

print(district_name_check, n = 20)

# Compare district-name counts with state-district pairs
geography_summary <- modeling_data |>
  summarise(
    unique_states = n_distinct(state_name),
    unique_district_names = n_distinct(
      district_name, na.rm = TRUE
    ),
    unique_state_district_pairs = n_distinct(
      state_name, district_name, na.rm = TRUE
    ),
    missing_districts = sum(is.na(district_name))
  )

print(geography_summary)



# ============================================================
# MILESTONE 2 - STEP 4H
# Create combined geographic feature
# ============================================================

modeling_data <- modeling_data |>
  mutate(
    state_district = if_else(
      is.na(district_name) |
        trimws(district_name) == "",
      NA_character_,
      paste(state_name, district_name, sep = " | ")
    )
  )

# Validate the new geographic feature
geographic_feature_validation <- modeling_data |>
  summarise(
    total_cases = n(),
    missing_state_district = sum(is.na(state_district)),
    unique_state_district = n_distinct(
      state_district,
      na.rm = TRUE
    )
  )

print(geographic_feature_validation)

# Confirm updated dimensions
dim(modeling_data)


# ============================================================
# MILESTONE 2 - STEP 4I
# Court and judicial-position frequency assessment
# ============================================================

# Frequency of each court name
court_frequency <- modeling_data |>
  count(court_name, name = "case_count", sort = TRUE)

# Frequency of each judicial position
judge_frequency <- modeling_data |>
  count(judge_position, name = "case_count", sort = TRUE)

# Summarize category frequency distribution
court_judge_summary <- tibble(
  variable = c("court_name", "judge_position"),
  unique_categories = c(
    nrow(court_frequency),
    nrow(judge_frequency)
  ),
  categories_under_10 = c(
    sum(court_frequency$case_count < 10),
    sum(judge_frequency$case_count < 10)
  ),
  categories_under_50 = c(
    sum(court_frequency$case_count < 50),
    sum(judge_frequency$case_count < 50)
  ),
  median_cases_per_category = c(
    median(court_frequency$case_count),
    median(judge_frequency$case_count)
  ),
  maximum_cases_per_category = c(
    max(court_frequency$case_count),
    max(judge_frequency$case_count)
  )
)

print(court_judge_summary, width = Inf)

# Inspect the most frequent categories
print(head(court_frequency, 10), n = 10)
print(head(judge_frequency, 10), n = 10)



# ============================================================
# MILESTONE 2 - STEP 4J
# Legal Act and Section frequency assessment
# ============================================================

# Count legal Act categories
act_frequency <- modeling_data |>
  count(act_name, name = "case_count", sort = TRUE)

# Count legal Section categories
section_frequency <- modeling_data |>
  count(section_name, name = "case_count", sort = TRUE)

# Summarize category frequencies
legal_category_summary <- tibble(
  variable = c("act_name", "section_name"),

  unique_categories = c(
    n_distinct(modeling_data$act_name, na.rm = TRUE),
    n_distinct(modeling_data$section_name, na.rm = TRUE)
  ),

  categories_under_10 = c(
    sum(act_frequency$case_count < 10, na.rm = TRUE),
    sum(section_frequency$case_count < 10, na.rm = TRUE)
  ),

  categories_under_50 = c(
    sum(act_frequency$case_count < 50, na.rm = TRUE),
    sum(section_frequency$case_count < 50, na.rm = TRUE)
  ),

  median_cases_per_category = c(
    median(act_frequency$case_count),
    median(section_frequency$case_count)
  ),

  maximum_cases_per_category = c(
    max(act_frequency$case_count),
    max(section_frequency$case_count)
  )
)

print(legal_category_summary, width = Inf)

# Inspect most frequent Act and Section values
print(head(act_frequency, 10), n = 10)
print(head(section_frequency, 10), n = 10)



# ============================================================
# MILESTONE 2 - STEP 4K
# Legal Act naming consistency
# ============================================================

act_name_quality <- modeling_data |>
  filter(!is.na(act_name)) |>
  mutate(
    act_name_standardized = act_name |>
      stringr::str_squish() |>
      stringr::str_to_lower()
  ) |>
  summarise(
    original_unique_acts = n_distinct(act_name),
    standardized_unique_acts =
      n_distinct(act_name_standardized),
    reduction = original_unique_acts -
      standardized_unique_acts
  )

print(act_name_quality)

# Identify standardized names with multiple raw versions
act_name_variations <- modeling_data |>
  filter(!is.na(act_name)) |>
  mutate(
    act_name_standardized = act_name |>
      stringr::str_squish() |>
      stringr::str_to_lower()
  ) |>
  group_by(act_name_standardized) |>
  summarise(
    raw_versions = n_distinct(act_name),
    case_count = n(),
    examples = paste(
      head(sort(unique(act_name)), 3),
      collapse = " | "
    ),
    .groups = "drop"
  ) |>
  filter(raw_versions > 1) |>
  arrange(desc(case_count))

print(head(act_name_variations, 15), width = Inf)


# ============================================================
# MILESTONE 2 - STEP 4L
# Standardize legal Act names
# ============================================================

modeling_data <- modeling_data |>
  mutate(
    act_name_clean = act_name |>
      stringr::str_squish() |>
      stringr::str_to_lower(),

    act_name_clean = na_if(
      act_name_clean, ""
    )
  )

# Compare original and standardized categories
act_standardization_summary <- modeling_data |>
  summarise(
    total_cases = n(),
    original_unique_acts = n_distinct(
      act_name, na.rm = TRUE
    ),
    cleaned_unique_acts = n_distinct(
      act_name_clean, na.rm = TRUE
    ),
    missing_original = sum(is.na(act_name)),
    missing_cleaned = sum(is.na(act_name_clean))
  )

print(act_standardization_summary)

# Confirm dimensions
dim(modeling_data)


# ============================================================
# MILESTONE 2 - STEP 4M
# Rare-category assessment for cleaned legal Acts
# ============================================================

act_clean_frequency <- modeling_data |>
  filter(!is.na(act_name_clean)) |>
  count(act_name_clean, name = "case_count")

act_rarity_summary <- tibble(
  threshold = c("Fewer than 10", "Fewer than 50",
                "Fewer than 100"),
  rare_categories = c(
    sum(act_clean_frequency$case_count < 10),
    sum(act_clean_frequency$case_count < 50),
    sum(act_clean_frequency$case_count < 100)
  ),
  cases_in_rare_categories = c(
    sum(act_clean_frequency$case_count[
      act_clean_frequency$case_count < 10
    ]),
    sum(act_clean_frequency$case_count[
      act_clean_frequency$case_count < 50
    ]),
    sum(act_clean_frequency$case_count[
      act_clean_frequency$case_count < 100
    ])
  )
) |>
  mutate(
    pct_of_nonmissing_cases = round(
      cases_in_rare_categories /
        sum(act_clean_frequency$case_count) * 100,
      2
    )
  )

print(act_rarity_summary, n = Inf)




# ============================================================
# MILESTONE 2 - STEP 4N
# Legal Section data-quality assessment
# ============================================================

# Standardize whitespace for diagnostic purposes
section_quality_data <- modeling_data |>
  mutate(
    section_clean_temp = stringr::str_squish(
      section_name
    )
  )

# Count missing and common placeholder values
section_quality_summary <- section_quality_data |>
  summarise(
    total_cases = n(),
    missing_sections = sum(is.na(section_name)),
    blank_sections = sum(
      !is.na(section_clean_temp) &
        section_clean_temp == ""
    ),
    dot_placeholders = sum(
      !is.na(section_clean_temp) &
        section_clean_temp == "."
    ),
    unique_original = n_distinct(
      section_name, na.rm = TRUE
    ),
    unique_trimmed = n_distinct(
      section_clean_temp, na.rm = TRUE
    )
  )

print(section_quality_summary)

# Inspect the most frequent nonmissing values
section_quality_data |>
  filter(!is.na(section_clean_temp)) |>
  count(section_clean_temp, sort = TRUE) |>
  head(20) |>
  print(n = 20)


# ============================================================
# MILESTONE 2 - STEP 4O
# Legal Section formatting assessment
# ============================================================

section_format_summary <- modeling_data |>
  mutate(
    section_text = stringr::str_squish(section_name),

    section_format = case_when(
      is.na(section_text) ~ "Missing",

      section_text %in% c(
        "", ".", "-", "--", "---", "NA", "N/A"
      ) ~ "Placeholder",

      stringr::str_detect(
        section_text, "^[0-9]+$"
      ) ~ "Single numeric section",

      stringr::str_detect(
        section_text, "[,;/+]"
      ) ~ "Contains separators",

      TRUE ~ "Other text or mixed format"
    )
  ) |>
  count(section_format, name = "case_count") |>
  mutate(
    percentage = round(
      case_count / sum(case_count) * 100, 2
    )
  ) |>
  arrange(desc(case_count))

print(section_format_summary, n = Inf)


# ============================================================
# MILESTONE 2 - STEP 4P
# Create Section-format feature
# ============================================================

modeling_data <- modeling_data |>
  mutate(
    section_text = stringr::str_squish(section_name),

    section_format = case_when(
      is.na(section_text) ~ "Missing",

      section_text %in% c(
        "", ".", "-", "--", "---", "NA", "N/A"
      ) ~ "Placeholder",

      stringr::str_detect(
        section_text, "^[0-9]+$"
      ) ~ "Single numeric section",

      stringr::str_detect(
        section_text, "[,;/+]"
      ) ~ "Contains separators",

      TRUE ~ "Other text or mixed format"
    ),

    section_format = factor(section_format)
  ) |>
  select(-section_text)

# Validate the feature
section_feature_validation <- modeling_data |>
  summarise(
    total_cases = n(),
    missing_section_format = sum(is.na(section_format)),
    unique_section_formats = n_distinct(section_format)
  )

print(section_feature_validation)

# Confirm category distribution
modeling_data |>
  count(section_format, sort = TRUE) |>
  print(n = Inf)

# Confirm dimensions
dim(modeling_data)


# ============================================================
# MILESTONE 2 - STEP 5A
# Examine case resolution time distribution
# ============================================================

duration_summary <- modeling_data |>
  summarise(
    total_cases = n(),
    missing_duration = sum(is.na(duration_days)),
    minimum_days = min(duration_days, na.rm = TRUE),
    mean_days = round(mean(duration_days, na.rm = TRUE), 2),
    median_days = median(duration_days, na.rm = TRUE),
    sd_days = round(sd(duration_days, na.rm = TRUE), 2),
    p75 = quantile(duration_days, 0.75, na.rm = TRUE),
    p90 = quantile(duration_days, 0.90, na.rm = TRUE),
    p95 = quantile(duration_days, 0.95, na.rm = TRUE),
    p99 = quantile(duration_days, 0.99, na.rm = TRUE),
    maximum_days = max(duration_days, na.rm = TRUE),
    zero_duration = sum(duration_days == 0, na.rm = TRUE),
    negative_duration = sum(duration_days < 0, na.rm = TRUE)
  )

print(duration_summary, width = Inf)


# ============================================================
# MILESTONE 2 - STEP 5B
# Compare original and log-transformed target
# ============================================================

library(ggplot2)

# Original duration distribution
plot_duration_original <- ggplot(
  modeling_data,
  aes(x = duration_days)
) +
  geom_histogram(
    binwidth = 100,
    fill = "#2563EB",
    color = "white"
  ) +
  labs(
    title = "Distribution of Case Resolution Time",
    x = "Resolution Time (Days)",
    y = "Number of Cases"
  ) +
  theme_minimal()

print(plot_duration_original)

# Log-transformed duration distribution
plot_duration_log <- ggplot(
  modeling_data,
  aes(x = log1p(duration_days))
) +
  geom_histogram(
    bins = 50,
    fill = "#0F766E",
    color = "white"
  ) +
  labs(
    title = "Log-Transformed Case Resolution Time",
    x = "log(1 + Resolution Time in Days)",
    y = "Number of Cases"
  ) +
  theme_minimal()

print(plot_duration_log)

print(plot_duration_original)





# ============================================================
# MILESTONE 2 - STEP 6A
# Verify existing modeling_data
# ============================================================

modeling_data |>
  summarise(
    total_cases = n(),
    total_variables = ncol(modeling_data),
    missing_target = sum(is.na(duration_days))
  ) |>
  print(width = Inf)

dim(modeling_data)



# ============================================================
# MILESTONE 2 - STEP 11A
# Identify numeric variables for correlation analysis
# ============================================================

library(dplyr)
library(tidyr)

numeric_variable_summary <- modeling_data |>
  select(
    -starts_with("female")
  ) |>
  select(where(is.numeric)) |>
  summarise(
    across(
      everything(),
      list(
        missing = ~sum(is.na(.x)),
        unique_values = ~n_distinct(.x, na.rm = TRUE),
        minimum = ~min(.x, na.rm = TRUE),
        maximum = ~max(.x, na.rm = TRUE)
      )
    )
  ) |>
  pivot_longer(
    cols = everything(),
    names_to = c("variable", ".value"),
    names_pattern = "^(.*)_(missing|unique_values|minimum|maximum)$"
  )

print(numeric_variable_summary, n = Inf, width = Inf)

# Confirm cleaned gender variables exist
modeling_data |>
  select(
    gender_defendant,
    gender_petitioner,
    gender_adv_def,
    gender_adv_pet
  ) |>
  glimpse()


# Create the log-transformed target variable
modeling_data <- modeling_data |>
  mutate(
    log_duration_days = log1p(duration_days)
  )

# Verify the new variable
modeling_data |>
  select(duration_days, log_duration_days) |>
  head()

dim(modeling_data)


# ============================================================
# RECOVERY STEP 3 - SAVE MODELING DATASET
# ============================================================

# Confirm dataset dimensions
dim(modeling_data)

# Confirm target exists
sum(is.na(modeling_data$log_duration_days))

# Save checkpoint
saveRDS(
  modeling_data,
  "data/checkpoints/modeling_data.rds"
)

# Verify checkpoint
file.exists("data/checkpoints/modeling_data.rds")



# ============================================================
# MILESTONE 2 - STEP 11B
# Correlation matrix for meaningful numeric variables
# ============================================================
# Step 11B: Correlation matrix

library(corrplot)

correlation_matrix <- modeling_data |>
  select(log_duration_days,
         year,
         number_sections_ipc
  ) |>
  cor(use = "complete.obs")

correlation_matrix

# Visualize correlations
corrplot(correlation_matrix)


# ============================================================
# CHECKPOINT 2 - CORRELATION ANALYSIS
# ============================================================

# Save the correlation matrix
saveRDS(
  correlation_matrix,
  "data/checkpoints/correlation_matrix.rds"
)

# Verify the saved checkpoint
file.exists("data/checkpoints/correlation_matrix.rds")

# Verify the matrix dimensions
dim(correlation_matrix)

# Display the correlation matrix
correlation_matrix



# ============================================================
# MILESTONE 2 - STEP 12A
# Case characteristics and resolution time
# ============================================================

# 1. Resolution time by case type
case_type_duration_summary <- modeling_data |>
  group_by(case_type_group) |>
  summarise(
    total_cases = n(),
    mean_duration = round(mean(duration_days), 2),
    median_duration = median(duration_days),
    sd_duration = round(sd(duration_days), 2)
  ) |>
  mutate(
    percentage = round(
      total_cases / sum(total_cases) * 100, 2
    )
  ) |>
  arrange(desc(total_cases))

print(case_type_duration_summary, n = Inf)


# 2. Resolution time by criminal classification
criminal_duration_summary <- modeling_data |>
  group_by(criminal) |>
  summarise(
    total_cases = n(),
    mean_duration = round(mean(duration_days), 2),
    median_duration = median(duration_days),
    sd_duration = round(sd(duration_days), 2)
  ) |>
  mutate(
    percentage = round(
      total_cases / sum(total_cases) * 100, 2
    )
  ) |>
  arrange(desc(total_cases))

print(criminal_duration_summary, n = Inf)


# ============================================================
# MILESTONE 2 - STEP 12B
# Geographic differences in case resolution time
# ============================================================

# 1. State-level summary
state_duration_summary <- modeling_data |>
  group_by(state_name) |>
  summarise(
    total_cases = n(),
    mean_duration = round(mean(duration_days), 2),
    median_duration = median(duration_days),
    sd_duration = round(sd(duration_days), 2)
  ) |>
  mutate(
    percentage = round(total_cases / sum(total_cases) * 100, 2)
  ) |>
  arrange(desc(total_cases))

print(state_duration_summary, n = Inf)


# 2. District-level summary
district_duration_summary <- modeling_data |>
  group_by(state_district) |>
  summarise(
    total_cases = n(),
    mean_duration = round(mean(duration_days), 2),
    median_duration = median(duration_days),
    sd_duration = round(sd(duration_days), 2)
  ) |>
  arrange(desc(total_cases))

# Display 20 districts with the most cases
print(head(district_duration_summary, 20))
print(state_duration_summary, n = Inf)


# ============================================================
# MILESTONE 2 - STEP 12C
# Filing calendar and case resolution time
# ============================================================

# 1. Resolution time by filing month
filing_month_summary <- modeling_data |>
  group_by(filing_month) |>
  summarise(
    total_cases = n(),
    mean_duration = round(mean(duration_days), 2),
    median_duration = median(duration_days),
    sd_duration = round(sd(duration_days), 2)
  ) |>
  mutate(
    percentage = round(total_cases / sum(total_cases) * 100, 2)
  ) |>
  arrange(filing_month)

print(filing_month_summary, n = Inf)


# 2. Resolution time by filing weekday
filing_weekday_summary <- modeling_data |>
  group_by(filing_weekday) |>
  summarise(
    total_cases = n(),
    mean_duration = round(mean(duration_days), 2),
    median_duration = median(duration_days),
    sd_duration = round(sd(duration_days), 2)
  ) |>
  mutate(
    percentage = round(total_cases / sum(total_cases) * 100, 2)
  ) |>
  arrange(desc(total_cases))

print(filing_weekday_summary, n = Inf)


# ============================================================
# MILESTONE 2 - STEP 12D
# Legal information and resolution time
# ============================================================

# 1. Top 15 legal Acts by case count
act_duration_summary <- modeling_data |>
  group_by(act_name_clean) |>
  summarise(
    total_cases = n(),
    mean_duration = round(mean(duration_days), 2),
    median_duration = median(duration_days),
    sd_duration = round(sd(duration_days), 2)
  ) |>
  arrange(desc(total_cases))

print(head(act_duration_summary, 15))


# 2. Resolution time by Section format
section_duration_summary <- modeling_data |>
  group_by(section_format) |>
  summarise(
    total_cases = n(),
    mean_duration = round(mean(duration_days), 2),
    median_duration = median(duration_days),
    sd_duration = round(sd(duration_days), 2)
  ) |>
  arrange(desc(total_cases))

print(section_duration_summary, n = Inf)


# 3. Resolution time by bailable classification
bailable_duration_summary <- modeling_data |>
  group_by(bailable_ipc) |>
  summarise(
    total_cases = n(),
    mean_duration = round(mean(duration_days), 2),
    median_duration = median(duration_days),
    sd_duration = round(sd(duration_days), 2)
  ) |>
  arrange(desc(total_cases))

print(bailable_duration_summary, n = Inf)



# ============================================================
# MILESTONE 2 - STEP 12E
# Gender classifications and resolution time
# ============================================================

# Defendant gender
gender_defendant_summary <- modeling_data |>
  group_by(gender_defendant) |>
  summarise(
    total_cases = n(),
    mean_duration = round(mean(duration_days), 2),
    median_duration = median(duration_days),
    sd_duration = round(sd(duration_days), 2)
  ) |>
  arrange(desc(total_cases))

print(gender_defendant_summary, n = Inf)


# Petitioner gender
gender_petitioner_summary <- modeling_data |>
  group_by(gender_petitioner) |>
  summarise(
    total_cases = n(),
    mean_duration = round(mean(duration_days), 2),
    median_duration = median(duration_days),
    sd_duration = round(sd(duration_days), 2)
  ) |>
  arrange(desc(total_cases))

print(gender_petitioner_summary, n = Inf)


# Defendant advocate gender
gender_adv_def_summary <- modeling_data |>
  group_by(gender_adv_def) |>
  summarise(
    total_cases = n(),
    mean_duration = round(mean(duration_days), 2),
    median_duration = median(duration_days),
    sd_duration = round(sd(duration_days), 2)
  ) |>
  arrange(desc(total_cases))

print(gender_adv_def_summary, n = Inf)


# Petitioner advocate gender
gender_adv_pet_summary <- modeling_data |>
  group_by(gender_adv_pet) |>
  summarise(
    total_cases = n(),
    mean_duration = round(mean(duration_days), 2),
    median_duration = median(duration_days),
    sd_duration = round(sd(duration_days), 2)
  ) |>
  arrange(desc(total_cases))

print(gender_adv_pet_summary, n = Inf)


# ============================================================
# MILESTONE 2 - STEP 12F
# Court and judicial information
# ============================================================

# 1. Court name
court_duration_summary <- modeling_data |>
  group_by(court_name) |>
  summarise(
    total_cases = n(),
    mean_duration = round(mean(duration_days), 2),
    median_duration = median(duration_days),
    sd_duration = round(sd(duration_days), 2)
  ) |>
  arrange(desc(total_cases))

print(head(court_duration_summary, 20))


# 2. Judge position
judge_position_summary <- modeling_data |>
  group_by(judge_position) |>
  summarise(
    total_cases = n(),
    mean_duration = round(mean(duration_days), 2),
    median_duration = median(duration_days),
    sd_duration = round(sd(duration_days), 2)
  ) |>
  arrange(desc(total_cases))

print(head(judge_position_summary, 20))


# ============================================================
# CHECKPOINT 3A - VERIFY CATEGORICAL SUMMARY TABLES
# ============================================================

summary_objects <- c(
  "case_type_duration_summary",
  "criminal_duration_summary",
  "state_duration_summary",
  "district_duration_summary",
  "filing_month_summary",
  "filing_weekday_summary",
  "act_duration_summary",
  "section_duration_summary",
  "bailable_duration_summary",
  "gender_defendant_summary",
  "gender_petitioner_summary",
  "gender_adv_def_summary",
  "gender_adv_pet_summary",
  "court_duration_summary",
  "judge_position_summary"
)

data.frame(
  Summary_Table = summary_objects,
  Available = summary_objects %in% ls()
)


# ============================================================
# CHECKPOINT 3B - SAVE CATEGORICAL DESCRIPTIVE STATISTICS
# ============================================================

# Collect all 15 summary tables
categorical_summaries <- mget(summary_objects)

# Save all tables in one checkpoint
saveRDS(
  categorical_summaries,
  "data/checkpoints/categorical_descriptive_stats.rds"
)

# Verify the saved checkpoint
file.exists("data/checkpoints/categorical_descriptive_stats.rds")

# Verify the number of saved tables
length(readRDS(
  "data/checkpoints/categorical_descriptive_stats.rds"
))




# ============================================================
# MILESTONE 2 - DATE QUALITY CLEANING (PROVISIONAL)
# Use 2020-12-31 as the analytical decision-date cutoff.
# This is not a verified official DDL extraction cutoff.
# Original descriptive summaries and modeling_data.rds above
# intentionally retain all 899,987 cases.
# ============================================================

# Preserve original dataset on disk; avoid a second large in-memory copy.
decision_cutoff <- as.Date("2020-12-31")
original_case_count <- nrow(modeling_data)

# Audit the records excluded from modeling.
date_excluded_cases <- modeling_data |>
  filter(!is.na(date_of_decision) & date_of_decision > decision_cutoff)

# Validate dates and calculated durations before excluding anything.
stopifnot(
  sum(is.na(modeling_data$date_of_filing)) == 0,
  sum(is.na(modeling_data$date_of_decision)) == 0,
  sum(modeling_data$duration_days != as.numeric(
    modeling_data$date_of_decision - modeling_data$date_of_filing
  ), na.rm = TRUE) == 0
)

modeling_data <- modeling_data |>
  filter(!is.na(date_of_decision) & date_of_decision <= decision_cutoff)

stopifnot(
  original_case_count == 899987,
  nrow(date_excluded_cases) == 12,
  nrow(modeling_data) == 899975,
  nrow(modeling_data) + nrow(date_excluded_cases) == original_case_count
)

saveRDS(date_excluded_cases, "data/checkpoints/date_excluded_cases.rds")
saveRDS(modeling_data, "data/checkpoints/modeling_data_date_cleaned.rds")

print(data.frame(
  Dataset = c("Original", "Cleaned for modeling", "Excluded for audit"),
  Cases = c(original_case_count, nrow(modeling_data), nrow(date_excluded_cases))
))

# Free the audit table from RAM; its checkpoint is retained.
rm(date_excluded_cases)
gc()


# ============================================================
# MILESTONE 2 - STEP 13
# Create training and testing datasets
# ============================================================

library(tidymodels)

# Set seed for reproducibility
set.seed(681)

# Create 80/20 train-test split
case_split <- initial_split(
  modeling_data,
  prop = 0.80,
  strata = log_duration_days
)

# Extract training and testing datasets
case_train <- training(case_split)
case_test <- testing(case_split)

# Verify dataset sizes
nrow(case_train)
nrow(case_test)



# ============================================================
# CHECKPOINT 4 - SAVE TRAIN/TEST SPLIT
# ============================================================

# Verify the split dimensions
dim(case_train)
dim(case_test)

# Save the original split
saveRDS(
  case_split,
  "data/checkpoints/case_split.rds"
)

# Verify the checkpoint
file.exists("data/checkpoints/case_split.rds")



# ============================================================
# MILESTONE 2 - STEP 14A
# Verify training and testing distributions
# ============================================================

# Training dataset summary
train_summary <- case_train |>
  summarise(
    total_cases = n(),
    mean_duration = round(mean(duration_days), 2),
    median_duration = median(duration_days),
    sd_duration = round(sd(duration_days), 2),
    mean_log_duration = round(mean(log_duration_days), 3),
    median_log_duration = round(median(log_duration_days), 3)
  )

# ============================================================
# MILESTONE 2 - STEP 14B
# Check categorical coverage across training and testing
# ============================================================

categorical_variables <- c(
  "state_name",
  "case_type_group",
  "state_district",
  "filing_month",
  "filing_weekday"
)

category_coverage <- data.frame(
  variable = categorical_variables,
  train_categories = sapply(
    case_train[categorical_variables],
    function(x) n_distinct(x, na.rm = TRUE)
  ),
  test_categories = sapply(
    case_test[categorical_variables],
    function(x) n_distinct(x, na.rm = TRUE)
  )
)

print(category_coverage)

# Testing dataset summary
test_summary <- case_test |>
  summarise(
    total_cases = n(),
    mean_duration = round(mean(duration_days), 2),
    median_duration = median(duration_days),
    sd_duration = round(sd(duration_days), 2),
    mean_log_duration = round(mean(log_duration_days), 3),
    median_log_duration = round(median(log_duration_days), 3)
  )

print(train_summary, width = Inf)
print(test_summary, width = Inf)

# ============================================================
# MILESTONE 2 - STEP 15A
# Easy recipe with preprocessing
# ============================================================

recipe_easy <- recipe(
  log_duration_days ~ year + state_name + case_type_group, data = case_train) |>
  step_impute_mode(all_nominal_predictors()) |>
  step_normalize(all_numeric_predictors())|>
  step_dummy(all_nominal_predictors())


recipe_easy


# ============================================================
# CHECKPOINT 5A - SAVE EASY RECIPE
# ============================================================

# Confirm recipe exists
exists("recipe_easy")

# Save recipe definition
saveRDS(
  recipe_easy,
  "data/checkpoints/recipe_easy.rds"
)

# Verify checkpoint
file.exists("data/checkpoints/recipe_easy.rds")

# Display recipe
recipe_easy



# ============================================================
# MILESTONE 2 - STEP 15B
# Medium preprocessing recipe
# ============================================================

recipe_medium <- recipe(
  log_duration_days ~ year + state_district +
    case_type_group + filing_month +
    filing_weekday + criminal,
  data = case_train
) |>
  step_mutate(
    criminal = factor(
      criminal,
      levels = c(0, 1),
      labels = c("Non-criminal", "Criminal")
    )
  ) |>
  step_unknown(
    criminal,
    new_level = "Unknown"
  ) |>
  step_impute_mode(
    state_district,
    case_type_group,
    filing_month,
    filing_weekday
  ) |>
  step_other(
    state_district,
    threshold = 0.001
  ) |>
  step_normalize(all_numeric_predictors())|>
  step_dummy(all_nominal_predictors())

recipe_medium


# ============================================================
# CHECKPOINT 5B - SAVE MEDIUM RECIPE
# ============================================================

# Confirm recipe exists
exists("recipe_medium")

# Save recipe definition
saveRDS(
  recipe_medium,
  "data/checkpoints/recipe_medium.rds"
)

# Verify checkpoint
file.exists("data/checkpoints/recipe_medium.rds")

# Display recipe
recipe_medium

# ============================================================
# MILESTONE 2 - STEP 15C
# Hard preprocessing recipe
# ============================================================

recipe_hard <- recipe(
  log_duration_days ~
    year +
    state_district +
    case_type_group +
    filing_month +
    filing_weekday +
    criminal +
    act_name_clean +
    section_format +
    bailable_ipc +
    number_sections_ipc +
    judge_position +
    court_name +
    type_name_s,
  data = case_train
) |>
  step_mutate(
    criminal = factor(
      criminal,
      levels = c(0, 1),
      labels = c("Non-criminal", "Criminal")
    )
  ) |>
  step_unknown(
    criminal,
    act_name_clean,
    bailable_ipc,
    new_level = "Unknown"
  ) |>
  step_impute_median(
    number_sections_ipc
  ) |>
  step_impute_mode(
    state_district,
    case_type_group,
    filing_month,
    filing_weekday,
    judge_position,
    court_name,
    type_name_s
  ) |>
  step_other(
    state_district,
    threshold = 0.001
  ) |>
  step_other(
    act_name_clean,
    judge_position,
    court_name,
    type_name_s,
    threshold = 0.005
  ) |>
  step_normalize(all_numeric_predictors())|>
  step_dummy(all_nominal_predictors())

recipe_hard


# ============================================================
# CHECKPOINT 5C - SAVE HARD RECIPE
# ============================================================

# Confirm recipe exists
exists("recipe_hard")

# Save recipe definition
saveRDS(
  recipe_hard,
  "data/checkpoints/recipe_hard.rds"
)

# Verify checkpoint
file.exists("data/checkpoints/recipe_hard.rds")

# Display recipe
recipe_hard



# ============================================================
# MILESTONE 2 - STEP 15D
# Experimental recipe including cleaned gender variables
# ============================================================

recipe_experimental <- recipe(
  log_duration_days ~
    year +
    state_district +
    case_type_group +
    filing_month +
    filing_weekday +
    criminal +
    act_name_clean +
    section_format +
    bailable_ipc +
    number_sections_ipc +
    judge_position +
    court_name +
    type_name_s +
    gender_defendant +
    gender_petitioner +
    gender_adv_def +
    gender_adv_pet,
  data = case_train
) |>
  step_mutate(
    criminal = factor(
      criminal,
      levels = c(0, 1),
      labels = c("Non-criminal", "Criminal")
    )
  ) |>
  step_unknown(
    criminal,
    act_name_clean,
    bailable_ipc,
    gender_defendant,
    gender_petitioner,
    gender_adv_def,
    gender_adv_pet,
    new_level = "Unknown"
  ) |>
  step_impute_median(number_sections_ipc) |>
  step_impute_mode(
    state_district,
    case_type_group,
    filing_month,
    filing_weekday,
    judge_position,
    court_name,
    type_name_s
  ) |>
  step_other(
    state_district,
    threshold = 0.001
  ) |>
  step_other(
    act_name_clean,
    judge_position,
    court_name,
    type_name_s,
    threshold = 0.005
  ) |>
  step_normalize(all_numeric_predictors()) |>
  step_dummy(all_nominal_predictors())

recipe_experimental


# ============================================================
# CHECKPOINT 5D - SAVE EXPERIMENTAL RECIPE
# ============================================================

# Confirm the recipe exists
exists("recipe_experimental")

# Save the recipe definition
saveRDS(
  recipe_experimental,
  "data/checkpoints/recipe_experimental.rds"
)

# Verify the checkpoint
file.exists("data/checkpoints/recipe_experimental.rds")

# Display the recipe
recipe_experimental


# ============================================================
# MILESTONE 2 - STEP 19: PREPARE AND VALIDATE RECIPES
# Memory-conscious version: never bake the full training dataset.
# Each recipe is trained on the cleaned training split, saved,
# then checked on a sample of 1,000 training observations.
# ============================================================

# Retain the exact same sample for each recipe validation.
recipe_validation_sample <- case_train[seq_len(min(1000L, nrow(case_train))), ]

# --- 19A: Easy ---
recipe_easy_prepped <- prep(recipe_easy, training = case_train, retain = FALSE)
saveRDS(recipe_easy_prepped, "data/checkpoints/recipe_easy_prepped.rds")
easy_sample <- bake(recipe_easy_prepped, new_data = recipe_validation_sample)
print(data.frame(recipe = "Easy", rows = nrow(easy_sample),
                 columns = ncol(easy_sample), missing = sum(is.na(easy_sample)),
                 outcome_present = "log_duration_days" %in% names(easy_sample)))
stopifnot(sum(is.na(easy_sample)) == 0,
          "log_duration_days" %in% names(easy_sample))
rm(easy_sample, recipe_easy_prepped)
gc()

# --- 19B: Medium ---
recipe_medium_prepped <- prep(recipe_medium, training = case_train, retain = FALSE)
saveRDS(recipe_medium_prepped, "data/checkpoints/recipe_medium_prepped.rds")
medium_sample <- bake(recipe_medium_prepped, new_data = recipe_validation_sample)
print(data.frame(recipe = "Medium", rows = nrow(medium_sample),
                 columns = ncol(medium_sample), missing = sum(is.na(medium_sample)),
                 outcome_present = "log_duration_days" %in% names(medium_sample)))
stopifnot(sum(is.na(medium_sample)) == 0,
          "log_duration_days" %in% names(medium_sample))
rm(medium_sample, recipe_medium_prepped)
gc()

# --- 19C: Hard ---
recipe_hard_prepped <- prep(recipe_hard, training = case_train, retain = FALSE)
saveRDS(recipe_hard_prepped, "data/checkpoints/recipe_hard_prepped.rds")
hard_sample <- bake(recipe_hard_prepped, new_data = recipe_validation_sample)
print(data.frame(recipe = "Hard", rows = nrow(hard_sample),
                 columns = ncol(hard_sample), missing = sum(is.na(hard_sample)),
                 outcome_present = "log_duration_days" %in% names(hard_sample)))
stopifnot(sum(is.na(hard_sample)) == 0,
          "log_duration_days" %in% names(hard_sample))
rm(hard_sample, recipe_hard_prepped)
gc()

# --- 19D: Experimental ---
recipe_experimental_prepped <- prep(
  recipe_experimental, training = case_train, retain = FALSE
)
saveRDS(recipe_experimental_prepped,
        "data/checkpoints/recipe_experimental_prepped.rds")
experimental_sample <- bake(recipe_experimental_prepped,
                            new_data = recipe_validation_sample)
print(data.frame(recipe = "Experimental", rows = nrow(experimental_sample),
                 columns = ncol(experimental_sample),
                 missing = sum(is.na(experimental_sample)),
                 outcome_present = "log_duration_days" %in% names(experimental_sample)))
stopifnot(sum(is.na(experimental_sample)) == 0,
          "log_duration_days" %in% names(experimental_sample))
rm(experimental_sample, recipe_experimental_prepped, recipe_validation_sample)
gc()

# ============================================================
# FINAL CHECKPOINT VERIFICATION
# ============================================================
checkpoint_files <- c(
  "modeling_data.rds", "correlation_matrix.rds",
  "categorical_descriptive_stats.rds", "date_excluded_cases.rds",
  "modeling_data_date_cleaned.rds", "case_split.rds",
  "recipe_easy.rds", "recipe_medium.rds", "recipe_hard.rds",
  "recipe_experimental.rds", "recipe_easy_prepped.rds",
  "recipe_medium_prepped.rds", "recipe_hard_prepped.rds",
  "recipe_experimental_prepped.rds"
)
checkpoint_status <- data.frame(
  Checkpoint = checkpoint_files,
  Exists = file.exists(file.path("data/checkpoints", checkpoint_files))
)
print(checkpoint_status, row.names = FALSE)
stopifnot(all(checkpoint_status$Exists))
cat("\nMilestone 2 preparation complete. Cleaned modeling cases:",
    nrow(modeling_data), "\n")


# ============================================================
# PHASE 4 - RESTORE MODELING ENVIRONMENT
# ============================================================

library(tidymodels)

# Load cleaned modeling dataset
modeling_data <- readRDS(
  "data/checkpoints/modeling_data_date_cleaned.rds"
)

# Load saved train/test split
saved_split <- readRDS(
  "data/checkpoints/case_split.rds"
)

case_train <- training(saved_split)
case_test <- testing(saved_split)

# Load four prepared recipes
recipe_easy_prepped <- readRDS(
  "data/checkpoints/recipe_easy_prepped.rds"
)

recipe_medium_prepped <- readRDS(
  "data/checkpoints/recipe_medium_prepped.rds"
)

recipe_hard_prepped <- readRDS(
  "data/checkpoints/recipe_hard_prepped.rds"
)

recipe_experimental_prepped <- readRDS(
  "data/checkpoints/recipe_experimental_prepped.rds"
)

# Verify restored objects
data.frame(
  Dataset = c("Cleaned Data", "Training", "Testing"),
  Records = c(
    nrow(modeling_data),
    nrow(case_train),
    nrow(case_test)
  )
)


# ============================================================
# PHASE 4 - STEP 1
# Calculate Mean and Median Baselines
# ============================================================

# Retrieve training data from the saved split
case_train <- rsample::training(saved_split)

# Calculate baseline predictions using training data only
baseline_mean <- mean(
  case_train$duration_days,
  na.rm = TRUE
)

baseline_median <- median(
  case_train$duration_days,
  na.rm = TRUE
)

# Display baseline values
baseline_summary <- data.frame(
  Baseline = c("Mean", "Median"),
  Predicted_Days = c(
    baseline_mean,
    baseline_median
  )
)

print(baseline_summary)



# PHASE 4 - STEP 2
# Evaluate mean and median baselines on training data

baseline_results <- data.frame(
  Baseline = c("Mean", "Median"),

  MAE = c(
    mean(abs(case_train$duration_days - baseline_mean)),
    mean(abs(case_train$duration_days - baseline_median))
  ),

  RMSE = c(
    sqrt(mean((case_train$duration_days - baseline_mean)^2)),
    sqrt(mean((case_train$duration_days - baseline_median)^2))
  ),

  R_Squared = c(
    1 - sum((case_train$duration_days - baseline_mean)^2) /
      sum((case_train$duration_days - baseline_mean)^2),

    1 - sum((case_train$duration_days - baseline_median)^2) /
      sum((case_train$duration_days - baseline_mean)^2)
  )
)

print(round(
  data.frame(
    MAE = baseline_results$MAE,
    RMSE = baseline_results$RMSE,
    R_Squared = baseline_results$R_Squared
  ),
  4
))

print(baseline_results)


# ============================================================
# PHASE 4 - STEP 3
# Create 5-Fold Cross-Validation
# ============================================================

set.seed(681)

case_folds <- vfold_cv(
  case_train,
  v = 5,
  strata = log_duration_days
)

# Verify the folds
print(case_folds)


# ============================================================
# PHASE 4 - STEP 4
# Cross-Validate Mean and Median Baselines
# ============================================================

baseline_cv_results <- purrr::map_dfr(
  seq_len(nrow(case_folds)),
  function(i) {

    fold_train <- rsample::analysis(case_folds$splits[[i]])
    fold_valid <- rsample::assessment(case_folds$splits[[i]])

    actual <- fold_valid$duration_days

    predictions <- list(
      Mean = rep(
        mean(fold_train$duration_days),
        length(actual)
      ),
      Median = rep(
        median(fold_train$duration_days),
        length(actual)
      )
    )

    purrr::imap_dfr(
      predictions,
      function(predicted, baseline_name) {
        tibble::tibble(
          Fold = i,
          Baseline = baseline_name,
          MAE = yardstick::mae_vec(actual, predicted),
          RMSE = yardstick::rmse_vec(actual, predicted),
          R_Squared = yardstick::rsq_trad_vec(
            actual, predicted
          )
        )
      }
    )
  }
)

# Average performance across the five folds
baseline_cv_summary <- baseline_cv_results |>
  dplyr::group_by(Baseline) |>
  dplyr::summarise(
    MAE = mean(MAE),
    RMSE = mean(RMSE),
    R_Squared = mean(R_Squared),
    .groups = "drop"
  )

print(baseline_cv_summary)



# PHASE 4 - STEP 5
# Save baseline modeling checkpoints

saveRDS(
  baseline_results,
  "data/checkpoints/baseline_training_results.rds"
)

saveRDS(
  baseline_cv_results,
  "data/checkpoints/baseline_cv_results.rds"
)

saveRDS(
  baseline_cv_summary,
  "data/checkpoints/baseline_cv_summary.rds"
)

saveRDS(
  case_folds,
  "data/checkpoints/case_folds.rds"
)

# Verify saved checkpoints
file.exists(c(
  "data/checkpoints/baseline_training_results.rds",
  "data/checkpoints/baseline_cv_results.rds",
  "data/checkpoints/baseline_cv_summary.rds",
  "data/checkpoints/case_folds.rds"
))


# ============================================================
# PHASE 4 - STEP 6
# Define Linear Regression - Easy Model
# ============================================================

library(tidymodels)

# Define ordinary least squares regression
lm_easy_spec <- linear_reg() |>
  set_engine("lm") |>
  set_mode("regression")

# Display model specification
print(lm_easy_spec)


# ============================================================
# PHASE 4 - DEFINE RIDGE REGRESSION
# ============================================================

library(tidymodels)

model_ridge <- linear_reg(
  penalty = tune(), #compare these values using our five cross-validation folds and select the one with the lowest validation error.
  mixture = 0
) |>
  set_engine("glmnet") |>
  set_mode("regression")

# Verify the model specification
print(model_ridge)



# ============================================================
# PHASE 4 - STEP 9
# Define Lasso Regression
# ============================================================

library(tidymodels)

model_lasso <- linear_reg(
  penalty = tune(),
  mixture = 1
) |>
  set_engine("glmnet") |>
  set_mode("regression")

# Verify model specification
print(model_lasso)


# ============================================================
# PHASE 4 - STEP 10
# Define Decision Tree Regression
# ============================================================

library(tidymodels)

model_tree <- decision_tree(
  tree_depth = tune(),
  min_n = tune(),
  cost_complexity = tune()
) |>
  set_engine("rpart") |>
  set_mode("regression")

# Verify model specification
print(model_tree)


# ============================================================
# PHASE 4 - STEP 11A
# Linear Regression + Easy Recipe
# ============================================================


# Linear Regression + Easy Recipe

workflow_lm_easy <- workflow() |>
  add_recipe(recipe_easy) |>
  add_model(lm_easy_spec)



# Linear Regression + Medium Recipe
workflow_lm_medium <- workflow() |>
  add_recipe(recipe_medium) |>
  add_model(lm_easy_spec)

# Linear Regression + Hard Recipe
workflow_lm_hard <- workflow() |>
  add_recipe(recipe_hard) |>
  add_model(lm_easy_spec)

# Linear Regression + Experimental Recipe
workflow_lm_experimental <- workflow() |>
  add_recipe(recipe_experimental) |>
  add_model(lm_easy_spec)

# Verify all four Linear Regression workflows
print(workflow_lm_easy)
print(workflow_lm_medium)
print(workflow_lm_hard)
print(workflow_lm_experimental)


# ============================================================
# PHASE 4 - STEP 11D
# Create Ridge Regression Workflows
# ============================================================

# Ridge + Easy
workflow_ridge_easy <- workflow() |>
  add_recipe(recipe_easy) |>
  add_model(model_ridge)

# Ridge + Medium
workflow_ridge_medium <- workflow() |>
  add_recipe(recipe_medium) |>
  add_model(model_ridge)

# Ridge + Hard
workflow_ridge_hard <- workflow() |>
  add_recipe(recipe_hard) |>
  add_model(model_ridge)

# Ridge + Experimental
workflow_ridge_experimental <- workflow() |>
  add_recipe(recipe_experimental) |>
  add_model(model_ridge)

# Verify all four workflows
print(workflow_ridge_easy)
print(workflow_ridge_medium)
print(workflow_ridge_hard)
print(workflow_ridge_experimental)




# ============================================================
# PHASE 4 - STEP 11E
# Create Lasso Regression Workflows
# ============================================================

# Lasso + Easy
workflow_lasso_easy <- workflow() |>
  add_recipe(recipe_easy) |>
  add_model(model_lasso)

# Lasso + Medium
workflow_lasso_medium <- workflow() |>
  add_recipe(recipe_medium) |>
  add_model(model_lasso)

# Lasso + Hard
workflow_lasso_hard <- workflow() |>
  add_recipe(recipe_hard) |>
  add_model(model_lasso)

# Lasso + Experimental
workflow_lasso_experimental <- workflow() |>
  add_recipe(recipe_experimental) |>
  add_model(model_lasso)

# Verify all four workflows
print(workflow_lasso_easy)
print(workflow_lasso_medium)
print(workflow_lasso_hard)
print(workflow_lasso_experimental)



# ============================================================
# PHASE 4 - STEP 11F
# Create Decision Tree Regression Workflows
# ============================================================

# Decision Tree + Easy
workflow_tree_easy <- workflow() |>
  add_recipe(recipe_easy) |>
  add_model(model_tree)

# Decision Tree + Medium
workflow_tree_medium <- workflow() |>
  add_recipe(recipe_medium) |>
  add_model(model_tree)

# Decision Tree + Hard
workflow_tree_hard <- workflow() |>
  add_recipe(recipe_hard) |>
  add_model(model_tree)

# Decision Tree + Experimental
workflow_tree_experimental <- workflow() |>
  add_recipe(recipe_experimental) |>
  add_model(model_tree)

# Verify all four Decision Tree workflows
print(workflow_tree_easy)
print(workflow_tree_medium)
print(workflow_tree_hard)
print(workflow_tree_experimental)




# ============================================================
# PHASE 4 - STEP 12
# Save and Verify All 16 Workflows
# ============================================================

library(tidymodels)

# Collect all workflows
all_workflows <- list(
  lm_easy = workflow_lm_easy,
  lm_medium = workflow_lm_medium,
  lm_hard = workflow_lm_hard,
  lm_experimental = workflow_lm_experimental,

  ridge_easy = workflow_ridge_easy,
  ridge_medium = workflow_ridge_medium,
  ridge_hard = workflow_ridge_hard,
  ridge_experimental = workflow_ridge_experimental,

  lasso_easy = workflow_lasso_easy,
  lasso_medium = workflow_lasso_medium,
  lasso_hard = workflow_lasso_hard,
  lasso_experimental = workflow_lasso_experimental,

  tree_easy = workflow_tree_easy,
  tree_medium = workflow_tree_medium,
  tree_hard = workflow_tree_hard,
  tree_experimental = workflow_tree_experimental
)

# Verify workflow count and object classes
stopifnot(
  length(all_workflows) == 16,
  all(vapply(all_workflows, inherits,
             logical(1), "workflow"))
)

# Save all workflows in one checkpoint
saveRDS(
  all_workflows,
  "data/checkpoints/all_workflows.rds"
)

# Verify saved checkpoint
stopifnot(
  file.exists("data/checkpoints/all_workflows.rds")
)

# Display workflow inventory
workflow_inventory <- data.frame(
  Workflow = names(all_workflows),
  Status = "Created - Not Fitted"
)

print(workflow_inventory, row.names = FALSE)

cat("\nTotal workflows saved:", length(all_workflows), "\n")




# ============================================================
# PHASE 4 - STEP 13C
# Fit Linear Regression - Easy Recipe
# ============================================================

library(tidymodels)

# Fit the workflow using the training dataset
fitted_lm_easy <- workflow_lm_easy |>
  fit(data = case_train)

# Verify the fitted workflow
print(fitted_lm_easy)

# Save the fitted model
saveRDS(
  fitted_lm_easy,
  "data/checkpoints/fitted_lm_easy.rds"
)

cat("\nLinear Regression - Easy model fitted and saved.\n")



# Fit Linear Regression - Medium Recipe
fitted_lm_medium <- workflow_lm_medium |>
  fit(data = case_train)

# Verify the fitted workflow
print(fitted_lm_medium)

# Save the fitted model
saveRDS(
  fitted_lm_medium,
  "data/checkpoints/fitted_lm_medium.rds"
)



# Fit Linear Regression - Hard Recipe
fitted_lm_hard <- workflow_lm_hard |>
  fit(data = case_train)

# Verify the fitted workflow
print(fitted_lm_hard)

# Save the fitted model
saveRDS(
  fitted_lm_hard,
  "data/checkpoints/fitted_lm_hard.rds"
)
# ****************************************


# ============================================================
# PHASE 4 - STEP 15C
# Create 100K Experimental Training Sample
# ============================================================

library(tidymodels)

set.seed(681)

# Stratified random sampling by log case duration
experimental_split <- initial_split(
  case_train,
  prop = 100000 / nrow(case_train),
  strata = log_duration_days
)

# Extract the 100K training sample
case_train_experimental <- training(experimental_split)

# Check sample size
nrow(case_train_experimental)

# Compare original and sampled distributions
bind_rows(
  case_train |>
    summarise(
      Dataset = "Full Training",
      Records = n(),
      Mean_Days = mean(duration_days),
      Median_Days = median(duration_days)
    ),

  case_train_experimental |>
    summarise(
      Dataset = "Experimental 100K",
      Records = n(),
      Mean_Days = mean(duration_days),
      Median_Days = median(duration_days)
    )
)

print(case_train_experimental)

# Save the Experimental training sample
saveRDS(
  case_train_experimental,
  "data/checkpoints/case_train_experimental_100k.rds"
)



# Fit the Experimental workflow
fitted_lm_experimental <- workflow_lm_experimental |>
  fit(data = case_train_experimental)

# Verify the fitted workflow
print(fitted_lm_experimental)

# Save the fitted model
saveRDS(
  fitted_lm_experimental,
  "data/checkpoints/fitted_lm_experimental.rds"
)

# Verify checkpoint
file.exists(
  "data/checkpoints/fitted_lm_experimental.rds"
)

# ============================================================
# PHASE 4 - STEP 16B
# Restore All 16 Saved Workflows
# ============================================================

library(tidymodels)

# Load saved workflows
all_workflows <- readRDS(
  "data/checkpoints/all_workflows.rds"
)

# Restore each workflow to the R environment
for (workflow_name in names(all_workflows)) {

  assign(
    paste0("workflow_", workflow_name),
    all_workflows[[workflow_name]],
    envir = .GlobalEnv
  )
}

# Verify Ridge workflows
exists("workflow_ridge_easy")
exists("workflow_ridge_medium")
exists("workflow_ridge_hard")
exists("workflow_ridge_experimental")

# Verify tuning parameters
extract_parameter_set_dials(workflow_ridge_easy)


# ============================================================
# PHASE 4 - STEP 16C
# Restore 5-Fold Cross-Validation
# ============================================================

library(tidymodels)

# Load previously saved cross-validation folds
case_folds <- readRDS(
  "data/checkpoints/case_folds.rds"
)

# Verify number of folds
nrow(case_folds)

# Display fold identifiers
case_folds$id

# Verify the object type
class(case_folds)



# ============================================================
# PHASE 4 - STEP 16A
# Verify Ridge Regression Tuning Setup
# ============================================================

library(tidymodels)

# Restore penalty grid if necessary
if (!exists("ridge_grid")) {
  ridge_grid <- readRDS(
    "data/checkpoints/ridge_penalty_grid.rds"
  )
}

# Check penalty values
print(ridge_grid)

# Check tuning parameters for Ridge + Easy
extract_parameter_set_dials(workflow_ridge_easy)

# Verify five-fold cross-validation
nrow(case_folds)


# ============================================================
# PHASE 4 - STEP 16D
# Tune Ridge Regression - Easy Recipe
# ============================================================

#install.packages("glmnet")

library(glmnet)

library(tidymodels)

set.seed(681)

# Tune Ridge penalty using five-fold cross-validation
ridge_easy_tuned <- tune_grid(
  workflow_ridge_easy,
  resamples = case_folds,
  grid = ridge_grid,
  metrics = metric_set(mae, rmse, rsq),
  control = control_grid(
    save_pred = FALSE,
    verbose = TRUE,
    allow_par = FALSE
  )
)

# View cross-validation results
collect_metrics(ridge_easy_tuned)

# Save tuning results
saveRDS(
  ridge_easy_tuned,
  "data/checkpoints/ridge_easy_tuned.rds"
)


# ============================================================
# PHASE 4 - STEP 16F
# Save and Inspect Ridge Easy Tuning Results
# ============================================================

# Save tuning checkpoint
saveRDS(
  ridge_easy_tuned,
  "data/checkpoints/ridge_easy_tuned.rds"
)

# Display all penalty values and MAE results
ridge_easy_mae <- collect_metrics(ridge_easy_tuned) |>
  filter(.metric == "mae") |>
  arrange(mean)

print(ridge_easy_mae, n = 10)

# Identify best penalty based on log-scale MAE
show_best(
  ridge_easy_tuned,
  metric = "mae",
  n = 10
)


# ============================================================
# PHASE 4 - STEP 16G
# Save Ridge Easy Cross-Validation Predictions
# ============================================================

library(tidymodels)

set.seed(681)

ridge_easy_tuned <- tune_grid(
  workflow_ridge_easy,
  resamples = case_folds,
  grid = ridge_grid,
  metrics = metric_set(mae, rmse, rsq),
  control = control_grid(
    save_pred = TRUE,
    verbose = TRUE,
    allow_par = FALSE
  )
)

# Save updated tuning results
saveRDS(
  ridge_easy_tuned,
  "data/checkpoints/ridge_easy_tuned.rds"
)

# Verify saved predictions
ridge_easy_predictions <- collect_predictions(
  ridge_easy_tuned
)

# Check number of predictions
nrow(ridge_easy_predictions)


# ============================================================
# PHASE 4 - STEP 16H
# Calculate Ridge Easy CV Metrics in Days
# ============================================================

library(dplyr)
library(yardstick)

# Convert predictions and actual values back to days
ridge_easy_predictions <- ridge_easy_predictions |>
  mutate(
    actual_days = expm1(log_duration_days),
    predicted_days = expm1(.pred)
  )

# Calculate metrics for each penalty and fold
ridge_easy_fold_metrics <- ridge_easy_predictions |>
  group_by(penalty, id) |>
  summarise(
    MAE_days = mae_vec(actual_days, predicted_days),
    RMSE_days = rmse_vec(actual_days, predicted_days),
    R_squared = rsq_vec(actual_days, predicted_days),
    .groups = "drop"
  )

# Average metrics across the five folds
ridge_easy_day_metrics <- ridge_easy_fold_metrics |>
  group_by(penalty) |>
  summarise(
    MAE_days = mean(MAE_days),
    RMSE_days = mean(RMSE_days),
    R_squared = mean(R_squared),
    .groups = "drop"
  ) |>
  arrange(MAE_days)

# Display all 10 penalty results
print(ridge_easy_day_metrics, n = 10)

# Save the day-scale evaluation results
saveRDS(
  ridge_easy_day_metrics,
  "data/checkpoints/ridge_easy_day_metrics.rds"
)


# ============================================================
# PHASE 4 - STEP 16I
# Finalize and Fit Ridge Regression - Easy
# ============================================================

library(tidymodels)

# Select penalty with lowest day-scale MAE
best_ridge_easy <- ridge_easy_day_metrics |>
  arrange(MAE_days) |>
  slice(1) |>
  select(penalty)

print(best_ridge_easy)

# Finalize Ridge workflow
final_ridge_easy <- finalize_workflow(
  workflow_ridge_easy,
  best_ridge_easy
)

# Fit on complete training dataset
fitted_ridge_easy <- final_ridge_easy |>
  fit(data = case_train)

# Verify fitted model
print(fitted_ridge_easy)

# Save fitted model checkpoint
saveRDS(
  fitted_ridge_easy,
  "data/checkpoints/fitted_ridge_easy.rds"
)

# Verify checkpoint
file.exists(
  "data/checkpoints/fitted_ridge_easy.rds"
)


# ============================================================
# PHASE 4 - STEP 17A
# Tune Ridge Regression - Medium Recipe
# ============================================================

library(tidymodels)

set.seed(681)

ridge_medium_tuned <- tune_grid(
  workflow_ridge_medium,
  resamples = case_folds,
  grid = ridge_grid,
  metrics = metric_set(mae, rmse, rsq),
  control = control_grid(
    save_pred = TRUE,
    verbose = TRUE,
    allow_par = FALSE
  )
)

# Save tuning results
saveRDS(
  ridge_medium_tuned,
  "data/checkpoints/ridge_medium_tuned.rds"
)

# Display tuning metrics
collect_metrics(ridge_medium_tuned)


# ============================================================
# PHASE 4 - STEP 17L
# Update Medium Workflows with Corrected Recipe
# ============================================================

library(tidymodels)

# Ridge + Medium
workflow_ridge_medium <- workflow_ridge_medium |>
  update_recipe(recipe_medium_fixed)

# Lasso + Medium
workflow_lasso_medium <- workflow_lasso_medium |>
  update_recipe(recipe_medium_fixed)

# Decision Tree + Medium
workflow_tree_medium <- workflow_tree_medium |>
  update_recipe(recipe_medium_fixed)

# Verify the updated Ridge workflow
print(workflow_ridge_medium)

# Save corrected recipe
saveRDS(
  recipe_medium_fixed,
  "data/checkpoints/recipe_medium_fixed.rds"
)

# Save the three updated workflows
saveRDS(
  workflow_ridge_medium,
  "data/checkpoints/workflow_ridge_medium_fixed.rds"
)

saveRDS(
  workflow_lasso_medium,
  "data/checkpoints/workflow_lasso_medium_fixed.rds"
)

saveRDS(
  workflow_tree_medium,
  "data/checkpoints/workflow_tree_medium_fixed.rds"
)


# ============================================================
# PHASE 4 - STEP 17M
# Tune Ridge Regression - Medium (Corrected)
# ============================================================

library(tidymodels)

set.seed(681)

ridge_medium_tuned <- tune_grid(
  workflow_ridge_medium,
  resamples = case_folds,
  grid = ridge_grid,
  metrics = metric_set(mae, rmse, rsq),
  control = control_grid(
    save_pred = TRUE,
    verbose = TRUE,
    allow_par = FALSE
  )
)

# Save tuning results
saveRDS(
  ridge_medium_tuned,
  "data/checkpoints/ridge_medium_tuned.rds"
)

# Display tuning metrics
collect_metrics(ridge_medium_tuned)


# ============================================================
# PHASE 4 - STEP 17O
# Evaluate Ridge Medium CV Predictions in Days
# ============================================================

library(tidymodels)

# Collect saved cross-validation predictions
ridge_medium_predictions <- collect_predictions(
  ridge_medium_tuned
)

# Convert predictions back into days
ridge_medium_predictions <- ridge_medium_predictions |>
  mutate(
    actual_days = expm1(log_duration_days),
    predicted_days = expm1(.pred)
  )

# Calculate metrics for each penalty and fold
ridge_medium_fold_metrics <- ridge_medium_predictions |>
  group_by(penalty, id) |>
  summarise(
    MAE_days = mae_vec(actual_days, predicted_days),
    RMSE_days = rmse_vec(actual_days, predicted_days),
    R_squared = rsq_vec(actual_days, predicted_days),
    .groups = "drop"
  )

# Average metrics across five folds
ridge_medium_day_metrics <- ridge_medium_fold_metrics |>
  group_by(penalty) |>
  summarise(
    MAE_days = mean(MAE_days),
    RMSE_days = mean(RMSE_days),
    R_squared = mean(R_squared),
    .groups = "drop"
  ) |>
  arrange(MAE_days)

# Display all penalty results
print(ridge_medium_day_metrics, n = 10)

# Save results
saveRDS(
  ridge_medium_day_metrics,
  "data/checkpoints/ridge_medium_day_metrics.rds"
)


# ============================================================
# PHASE 4 - STEP 17O
# Evaluate Ridge Medium CV Predictions in Days
# ============================================================

library(tidymodels)

# Collect saved cross-validation predictions
ridge_medium_predictions <- collect_predictions(
  ridge_medium_tuned
)

# Convert predictions back into days
ridge_medium_predictions <- ridge_medium_predictions |>
  mutate(
    actual_days = expm1(log_duration_days),
    predicted_days = expm1(.pred)
  )

# Calculate metrics for each penalty and fold
ridge_medium_fold_metrics <- ridge_medium_predictions |>
  group_by(penalty, id) |>
  summarise(
    MAE_days = mae_vec(actual_days, predicted_days),
    RMSE_days = rmse_vec(actual_days, predicted_days),
    R_squared = rsq_vec(actual_days, predicted_days),
    .groups = "drop"
  )

# Average metrics across five folds
ridge_medium_day_metrics <- ridge_medium_fold_metrics |>
  group_by(penalty) |>
  summarise(
    MAE_days = mean(MAE_days),
    RMSE_days = mean(RMSE_days),
    R_squared = mean(R_squared),
    .groups = "drop"
  ) |>
  arrange(MAE_days)

# Display all penalty results
print(ridge_medium_day_metrics, n = 10)

# Save results
saveRDS(
  ridge_medium_day_metrics,
  "data/checkpoints/ridge_medium_day_metrics.rds"
)


# ============================================================
# PHASE 4 - STEP 17P
# Finalize and Fit Ridge Regression - Medium
# ============================================================

library(tidymodels)

# Select penalty with lowest day-scale MAE
best_ridge_medium <- ridge_medium_day_metrics |>
  arrange(MAE_days) |>
  slice(1) |>
  select(penalty)

print(best_ridge_medium)

# Finalize the corrected Medium workflow
final_ridge_medium <- finalize_workflow(
  workflow_ridge_medium,
  best_ridge_medium
)

# Fit using the complete training dataset
fitted_ridge_medium <- final_ridge_medium |>
  fit(data = case_train)

# Verify fitted workflow
print(fitted_ridge_medium)

# Save fitted model checkpoint
saveRDS(
  fitted_ridge_medium,
  "data/checkpoints/fitted_ridge_medium.rds"
)

# Verify checkpoint
file.exists(
  "data/checkpoints/fitted_ridge_medium.rds"
)


# ============================================================
# PHASE 4 - STEP 18A
# Restore Ridge Regression - Hard Workflow
# ============================================================

library(tidymodels)
library(glmnet)

# Load the original saved workflow collection
all_workflows <- readRDS(
  "data/checkpoints/all_workflows.rds"
)

# Restore Ridge + Hard workflow
workflow_ridge_hard <- all_workflows$ridge_hard

# Verify workflow
print(workflow_ridge_hard)

# Verify tuning parameter
extract_parameter_set_dials(workflow_ridge_hard)

# Verify required objects
cat("CV folds:", nrow(case_folds), "\n")
cat("Penalty values:", nrow(ridge_grid), "\n")




# ============================================================
# PHASE 4 - STEP 18B
# Tune Ridge Regression - Hard Recipe
# ============================================================

library(tidymodels)

set.seed(681)

# Tune Ridge + Hard using five-fold cross-validation
ridge_hard_tuned <- tune_grid(
  workflow_ridge_hard,
  resamples = case_folds,
  grid = ridge_grid,
  metrics = metric_set(mae, rmse, rsq),
  control = control_grid(
    save_pred = TRUE,
    verbose = TRUE,
    allow_par = FALSE
  )
)

# Save tuning results
saveRDS(
  ridge_hard_tuned,
  "data/checkpoints/ridge_hard_tuned.rds"
)

# Display cross-validation metrics
collect_metrics(ridge_hard_tuned)



# ============================================================
# PHASE 4 - STEP 18J
# Handle Missing Act Names in Hard Recipe
# ============================================================

library(tidymodels)

# Add missing-value handling for act_name_clean
recipe_hard_fixed <- recipe_hard_fixed |>
  step_unknown(act_name_clean)

# Locate the new step
unknown_index <- length(recipe_hard_fixed$steps)

# Place it before step_novel
novel_index <- which(vapply(
  recipe_hard_fixed$steps,
  function(x) inherits(x, "step_novel"),
  logical(1)
))[1]

step_order <- seq_along(recipe_hard_fixed$steps)

step_order <- append(
  step_order[-unknown_index],
  unknown_index,
  after = novel_index - 1
)

recipe_hard_fixed$steps <- recipe_hard_fixed$steps[
  step_order
]

# Verify preprocessing order
data.frame(
  Step_Number = seq_along(recipe_hard_fixed$steps),
  Step_Type = vapply(
    recipe_hard_fixed$steps,
    function(x) class(x)[1],
    character(1)
  )
)


# ============================================================
# PHASE 4 - STEP 18K
# Retest Hard Recipe After Missing-Value Correction
# ============================================================

library(tidymodels)

# Prepare the updated Hard recipe
hard_fold1_fixed <- prep(
  recipe_hard_fixed,
  training = fold1_train,
  retain = FALSE
)

# Process Fold 1 validation data
hard_fold1_baked <- bake(
  hard_fold1_fixed,
  new_data = fold1_valid
)

# Verify results
cat(
  "Validation records:",
  nrow(hard_fold1_baked),
  "\n"
)

cat(
  "Processed columns:",
  ncol(hard_fold1_baked),
  "\n"
)

cat(
  "Total missing values:",
  sum(is.na(hard_fold1_baked)),
  "\n"
)

# Count columns that still contain missing values
cat(
  "Columns with missing values:",
  sum(colSums(is.na(hard_fold1_baked)) > 0),
  "\n"
)



# ============================================================
# PHASE 4 - STEP 18L
# Fix Duplicate "unknown" Category
# ============================================================

library(tidymodels)

# Change the label in the second step_unknown()
# Step 2 handles criminal
# Step 4 handles act_name_clean

recipe_hard_fixed$steps[[4]]$new_level <- "missing_act"

# Verify the updated label
recipe_hard_fixed$steps[[4]]$new_level

# Verify the targeted variable
tidy(recipe_hard_fixed, number = 4)



# ============================================================
# PHASE 4 - STEP 18M
# Validate Hard Recipe After Category Correction
# ============================================================

library(tidymodels)

# Prepare corrected Hard recipe on Fold 1 training data
hard_fold1_fixed <- prep(
  recipe_hard_fixed,
  training = fold1_train,
  retain = FALSE
)

# Apply preprocessing to Fold 1 validation data
hard_fold1_baked <- bake(
  hard_fold1_fixed,
  new_data = fold1_valid
)

# Verify validation results
cat("Validation records:", nrow(hard_fold1_baked), "\n")

cat("Processed columns:", ncol(hard_fold1_baked), "\n")

cat(
  "Total missing values:",
  sum(is.na(hard_fold1_baked)),
  "\n"
)

cat(
  "Columns with missing values:",
  sum(colSums(is.na(hard_fold1_baked)) > 0),
  "\n"
)


# ============================================================
# PHASE 4 - STEP 18N
# Save Corrected Hard Recipe and Update Workflows
# ============================================================

library(tidymodels)

# 1. Save corrected Hard recipe
saveRDS(
  recipe_hard_fixed,
  "data/checkpoints/recipe_hard_fixed.rds"
)

# 2. Update Ridge + Hard workflow
workflow_ridge_hard <- workflow_ridge_hard |>
  update_recipe(recipe_hard_fixed)

# 3. Update Lasso + Hard workflow
workflow_lasso_hard <- workflow_lasso_hard |>
  update_recipe(recipe_hard_fixed)

# 4. Update Decision Tree + Hard workflow
workflow_tree_hard <- workflow_tree_hard |>
  update_recipe(recipe_hard_fixed)

# 5. Save updated workflows
saveRDS(
  workflow_ridge_hard,
  "data/checkpoints/workflow_ridge_hard_fixed.rds"
)

saveRDS(
  workflow_lasso_hard,
  "data/checkpoints/workflow_lasso_hard_fixed.rds"
)

saveRDS(
  workflow_tree_hard,
  "data/checkpoints/workflow_tree_hard_fixed.rds"
)

# 6. Verify all four checkpoints
hard_checkpoints <- c(
  "recipe_hard_fixed.rds",
  "workflow_ridge_hard_fixed.rds",
  "workflow_lasso_hard_fixed.rds",
  "workflow_tree_hard_fixed.rds"
)

data.frame(
  Checkpoint = hard_checkpoints,
  Saved = file.exists(
    file.path("data/checkpoints", hard_checkpoints)
  )
)


# ============================================================
# PHASE 4 - STEP 18O
# Tune Ridge Regression - Hard (Corrected)
# ============================================================

library(tidymodels)
library(glmnet)

set.seed(681)

# Tune Ridge + Hard
ridge_hard_tuned <- tune_grid(
  workflow_ridge_hard,
  resamples = case_folds,
  grid = ridge_grid,
  metrics = metric_set(mae, rmse, rsq),
  control = control_grid(
    save_pred = TRUE,
    verbose = TRUE,
    allow_par = FALSE
  )
)

# Save tuning results
saveRDS(
  ridge_hard_tuned,
  "data/checkpoints/ridge_hard_tuned.rds"
)

# Display cross-validation metrics
collect_metrics(ridge_hard_tuned)


# ============================================================
# PHASE 4 - STEP 18Q
# Evaluate Ridge Hard Predictions in Days
# ============================================================

library(tidymodels)

# Check tuning warnings and errors
print(collect_notes(ridge_hard_tuned), n = 20)

# Collect saved CV predictions
ridge_hard_predictions <- collect_predictions(
  ridge_hard_tuned
)

# Convert logarithmic predictions back to days
ridge_hard_predictions <- ridge_hard_predictions |>
  mutate(
    actual_days = expm1(log_duration_days),
    predicted_days = expm1(.pred)
  )

# Calculate performance for each fold and penalty
ridge_hard_fold_metrics <- ridge_hard_predictions |>
  group_by(penalty, id) |>
  summarise(
    MAE_days = mae_vec(actual_days, predicted_days),
    RMSE_days = rmse_vec(actual_days, predicted_days),
    R_squared = rsq_vec(actual_days, predicted_days),
    .groups = "drop"
  )

# Average results across five folds
ridge_hard_day_metrics <- ridge_hard_fold_metrics |>
  group_by(penalty) |>
  summarise(
    MAE_days = mean(MAE_days),
    RMSE_days = mean(RMSE_days),
    R_squared = mean(R_squared),
    .groups = "drop"
  ) |>
  arrange(MAE_days)

# Display results
print(ridge_hard_day_metrics, n = 10)

# Save day-scale evaluation checkpoint
saveRDS(
  ridge_hard_day_metrics,
  "data/checkpoints/ridge_hard_day_metrics.rds"
)


# ============================================================
# PHASE 4 - STEP 18Q
# Evaluate Ridge Hard Predictions in Days
# ============================================================

library(tidymodels)

# Check tuning warnings and errors
print(collect_notes(ridge_hard_tuned), n = 20)

# Collect saved CV predictions
ridge_hard_predictions <- collect_predictions(
  ridge_hard_tuned
)

# Convert logarithmic predictions back to days
ridge_hard_predictions <- ridge_hard_predictions |>
  mutate(
    actual_days = expm1(log_duration_days),
    predicted_days = expm1(.pred)
  )

# Calculate performance for each fold and penalty
ridge_hard_fold_metrics <- ridge_hard_predictions |>
  group_by(penalty, id) |>
  summarise(
    MAE_days = mae_vec(actual_days, predicted_days),
    RMSE_days = rmse_vec(actual_days, predicted_days),
    R_squared = rsq_vec(actual_days, predicted_days),
    .groups = "drop"
  )

# Average results across five folds
ridge_hard_day_metrics <- ridge_hard_fold_metrics |>
  group_by(penalty) |>
  summarise(
    MAE_days = mean(MAE_days),
    RMSE_days = mean(RMSE_days),
    R_squared = mean(R_squared),
    .groups = "drop"
  ) |>
  arrange(MAE_days)

# Display results
print(ridge_hard_day_metrics, n = 10)

# Save day-scale evaluation checkpoint
saveRDS(
  ridge_hard_day_metrics,
  "data/checkpoints/ridge_hard_day_metrics.rds"
)


# ============================================================
# PHASE 4 - STEP 18R
# Finalize and Fit Ridge Regression - Hard
# ============================================================

library(tidymodels)

# Select the penalty with the lowest MAE in days
best_ridge_hard <- ridge_hard_day_metrics |>
  arrange(MAE_days) |>
  slice(1) |>
  select(penalty)

print(best_ridge_hard)

# Finalize the corrected Hard workflow
final_ridge_hard <- finalize_workflow(
  workflow_ridge_hard,
  best_ridge_hard
)

# Fit on the complete training dataset
fitted_ridge_hard <- final_ridge_hard |>
  fit(data = case_train)

# Save the fitted model checkpoint
saveRDS(
  fitted_ridge_hard,
  "data/checkpoints/fitted_ridge_hard.rds"
)

# Verify the checkpoint
file.exists(
  "data/checkpoints/fitted_ridge_hard.rds"
)



# ============================================================
# PHASE 4 - STEP 19A
# Restore Experimental Recipe and Training Sample
# ============================================================

library(tidymodels)

# Restore original Experimental recipe
recipe_experimental <- readRDS(
  "data/checkpoints/recipe_experimental.rds"
)

# Restore Experimental training sample
case_train_experimental <- readRDS(
  "data/checkpoints/case_train_experimental_100k.rds"
)

# Create separate 5-fold CV for Experimental
set.seed(681)

experimental_folds <- vfold_cv(
  case_train_experimental,
  v = 5,
  strata = log_duration_days
)

# Save folds for reproducibility
saveRDS(
  experimental_folds,
  "data/checkpoints/experimental_folds.rds"
)

# Verify setup
cat(
  "Experimental training records:",
  nrow(case_train_experimental),
  "\n"
)

cat(
  "Experimental CV folds:",
  nrow(experimental_folds),
  "\n"
)

# Display preprocessing steps
data.frame(
  Step_Number = seq_along(recipe_experimental$steps),
  Step_Type = vapply(
    recipe_experimental$steps,
    function(x) class(x)[1],
    character(1)
  )
)




# ============================================================
# PHASE 4 - STEP 19B
# Validate Experimental Recipe - Fold 1
# ============================================================

library(tidymodels)

# Extract Fold 1 training and validation data
experimental_fold1_train <- analysis(
  experimental_folds$splits[[1]]
)

experimental_fold1_valid <- assessment(
  experimental_folds$splits[[1]]
)

# Prepare the original Experimental recipe
experimental_fold1_prepped <- prep(
  recipe_experimental,
  training = experimental_fold1_train,
  retain = FALSE
)

# Apply preprocessing to validation data
experimental_fold1_baked <- tryCatch(
  bake(
    experimental_fold1_prepped,
    new_data = experimental_fold1_valid
  ),
  error = function(e) {
    message("Preprocessing error: ", conditionMessage(e))
    NULL
  }
)

# Display results only if preprocessing succeeds
if (!is.null(experimental_fold1_baked)) {

  cat(
    "Validation records:",
    nrow(experimental_fold1_baked),
    "\n"
  )

  cat(
    "Processed columns:",
    ncol(experimental_fold1_baked),
    "\n"
  )

  cat(
    "Missing values:",
    sum(is.na(experimental_fold1_baked)),
    "\n"
  )
}


# ============================================================
# PHASE 4 - STEP 19C
# Identify Missing Values in Experimental Recipe
# ============================================================

library(dplyr)
library(tidyr)

experimental_missing_summary <- experimental_fold1_baked |>
  summarise(
    across(
      everything(),
      ~ sum(is.na(.))
    )
  ) |>
  pivot_longer(
    cols = everything(),
    names_to = "Variable",
    values_to = "Missing_Count"
  ) |>
  filter(Missing_Count > 0) |>
  arrange(desc(Missing_Count))

# Display all columns containing missing values
print(experimental_missing_summary, n = Inf)

# Verify total missing values
cat(
  "Total missing values:",
  sum(experimental_missing_summary$Missing_Count),
  "\n"
)




# ============================================================
# PHASE 4 - STEP 19D
# Correct Experimental Recipe Preprocessing
# ============================================================

library(tidymodels)

# Start from the original untrained recipe
recipe_experimental_fixed <- recipe_experimental

# Add missing-category handling
recipe_experimental_fixed <- recipe_experimental_fixed |>
  step_unknown(
    act_name_clean,
    new_level = "missing_act"
  )

# Add unseen-category handling
recipe_experimental_fixed <- recipe_experimental_fixed |>
  step_novel(
    state_district,
    case_type_group,
    filing_month,
    filing_weekday,
    judge_position,
    court_name,
    type_name_s,
    act_name_clean
  )

# Move the two new steps before mode imputation
n <- length(recipe_experimental_fixed$steps)

impute_index <- which(vapply(
  recipe_experimental_fixed$steps,
  function(x) inherits(x, "step_impute_mode"),
  logical(1)
))[1]

original_steps <- seq_len(n - 2)

step_order <- append(
  original_steps,
  c(n - 1, n),
  after = impute_index - 1
)

recipe_experimental_fixed$steps <-
  recipe_experimental_fixed$steps[step_order]

# Verify preprocessing order
data.frame(
  Step_Number = seq_along(recipe_experimental_fixed$steps),
  Step_Type = vapply(
    recipe_experimental_fixed$steps,
    function(x) class(x)[1],
    character(1)
  )
)



# ============================================================
# PHASE 4 - STEP 19E
# Validate Corrected Experimental Recipe - Fold 1
# ============================================================

library(tidymodels)

# Prepare the corrected recipe using Fold 1 training data
experimental_fold1_fixed <- prep(
  recipe_experimental_fixed,
  training = experimental_fold1_train,
  retain = FALSE
)

# Apply preprocessing to Fold 1 validation data
experimental_fold1_baked <- bake(
  experimental_fold1_fixed,
  new_data = experimental_fold1_valid
)

# Verify processed records and columns
cat(
  "Validation records:",
  nrow(experimental_fold1_baked),
  "\n"
)

cat(
  "Processed columns:",
  ncol(experimental_fold1_baked),
  "\n"
)

# Check missing values
cat(
  "Total missing values:",
  sum(is.na(experimental_fold1_baked)),
  "\n"
)

cat(
  "Columns with missing values:",
  sum(colSums(is.na(experimental_fold1_baked)) > 0),
  "\n"
)


# ============================================================
# PHASE 4 - STEP 19F
# Save Corrected Experimental Recipe and Workflows
# ============================================================

library(tidymodels)

# 1. Save corrected Experimental recipe
saveRDS(
  recipe_experimental_fixed,
  "data/checkpoints/recipe_experimental_fixed.rds"
)

# 2. Update Ridge + Experimental
workflow_ridge_experimental <-
  workflow_ridge_experimental |>
  update_recipe(recipe_experimental_fixed)

# 3. Update Lasso + Experimental
workflow_lasso_experimental <-
  workflow_lasso_experimental |>
  update_recipe(recipe_experimental_fixed)

# 4. Update Decision Tree + Experimental
workflow_tree_experimental <-
  workflow_tree_experimental |>
  update_recipe(recipe_experimental_fixed)

# 5. Save updated workflows
saveRDS(
  workflow_ridge_experimental,
  "data/checkpoints/workflow_ridge_experimental_fixed.rds"
)

saveRDS(
  workflow_lasso_experimental,
  "data/checkpoints/workflow_lasso_experimental_fixed.rds"
)

saveRDS(
  workflow_tree_experimental,
  "data/checkpoints/workflow_tree_experimental_fixed.rds"
)

# 6. Verify checkpoints
experimental_checkpoints <- c(
  "recipe_experimental_fixed.rds",
  "workflow_ridge_experimental_fixed.rds",
  "workflow_lasso_experimental_fixed.rds",
  "workflow_tree_experimental_fixed.rds"
)

data.frame(
  Checkpoint = experimental_checkpoints,
  Saved = file.exists(
    file.path(
      "data/checkpoints",
      experimental_checkpoints
    )
  )
)





# ============================================================
# PHASE 4 - STEP 19G
# Tune Ridge Regression - Experimental
# ============================================================

library(tidymodels)
library(glmnet)

set.seed(681)

# Tune Ridge + Experimental using the 100K sample
ridge_experimental_tuned <- tune_grid(
  workflow_ridge_experimental,
  resamples = experimental_folds,
  grid = ridge_grid,
  metrics = metric_set(mae, rmse, rsq),
  control = control_grid(
    save_pred = TRUE,
    verbose = TRUE,
    allow_par = FALSE
  )
)

# Save tuning results
saveRDS(
  ridge_experimental_tuned,
  "data/checkpoints/ridge_experimental_tuned.rds"
)

# Display cross-validation metrics
collect_metrics(ridge_experimental_tuned)



# ============================================================
# PHASE 4 - STEP 19H
# Evaluate Ridge Experimental Predictions in Days
# ============================================================

library(tidymodels)

# Check for tuning errors
print(collect_notes(ridge_experimental_tuned), n = 20)

# Collect saved cross-validation predictions
ridge_experimental_predictions <- collect_predictions(
  ridge_experimental_tuned
)

# Convert log predictions back to actual days
ridge_experimental_predictions <- ridge_experimental_predictions |>
  mutate(
    actual_days = expm1(log_duration_days),
    predicted_days = expm1(.pred)
  )

# Calculate metrics for each penalty and fold
ridge_experimental_fold_metrics <- ridge_experimental_predictions |>
  group_by(penalty, id) |>
  summarise(
    MAE_days = mae_vec(actual_days, predicted_days),
    RMSE_days = rmse_vec(actual_days, predicted_days),
    R_squared = rsq_vec(actual_days, predicted_days),
    .groups = "drop"
  )

# Average metrics across five folds
ridge_experimental_day_metrics <- ridge_experimental_fold_metrics |>
  group_by(penalty) |>
  summarise(
    MAE_days = mean(MAE_days),
    RMSE_days = mean(RMSE_days),
    R_squared = mean(R_squared),
    .groups = "drop"
  ) |>
  arrange(MAE_days)

# Display results
print(ridge_experimental_day_metrics, n = 10)

# Save day-scale evaluation checkpoint
saveRDS(
  ridge_experimental_day_metrics,
  "data/checkpoints/ridge_experimental_day_metrics.rds"
)


# ============================================================
# PHASE 4 - STEP 19I
# Finalize and Fit Ridge Regression - Experimental
# ============================================================

library(tidymodels)

# Select penalty with lowest day-scale MAE
best_ridge_experimental <- ridge_experimental_day_metrics |>
  arrange(MAE_days) |>
  slice(1) |>
  select(penalty)

print(best_ridge_experimental)

# Finalize the corrected Experimental workflow
final_ridge_experimental <- finalize_workflow(
  workflow_ridge_experimental,
  best_ridge_experimental
)

# Fit using the 99,998-record Experimental training sample
fitted_ridge_experimental <- final_ridge_experimental |>
  fit(data = case_train_experimental)

# Save fitted model checkpoint
saveRDS(
  fitted_ridge_experimental,
  "data/checkpoints/fitted_ridge_experimental.rds"
)

# Verify checkpoint
file.exists(
  "data/checkpoints/fitted_ridge_experimental.rds"
)


# ============================================================
# PHASE 4 - STEP 20A
# Verify Lasso Regression - Easy Workflow
# ============================================================

library(tidymodels)
library(glmnet)

# Verify Lasso + Easy workflow
print(workflow_lasso_easy)

# Verify tuning parameters
extract_parameter_set_dials(workflow_lasso_easy)

# Verify cross-validation folds
cat("CV folds:", nrow(case_folds), "\n")

# Verify penalty grid
cat("Penalty values:", nrow(ridge_grid), "\n")




# ============================================================
# PHASE 4 - STEP 20B
# Tune Lasso Regression - Easy Recipe
# ============================================================

library(tidymodels)
library(glmnet)

# Restore required checkpoints if RStudio was restarted
if (!exists("case_folds")) {
  case_folds <- readRDS(
    "data/checkpoints/case_folds.rds"
  )
}

if (!exists("ridge_grid")) {
  ridge_grid <- readRDS(
    "data/checkpoints/ridge_penalty_grid.rds"
  )
}

if (!exists("workflow_lasso_easy")) {
  all_workflows <- readRDS(
    "data/checkpoints/all_workflows.rds"
  )

  workflow_lasso_easy <- all_workflows$lasso_easy
}

set.seed(681)

# Tune Lasso + Easy
lasso_easy_tuned <- tune_grid(
  workflow_lasso_easy,
  resamples = case_folds,
  grid = ridge_grid,
  metrics = metric_set(mae, rmse, rsq),
  control = control_grid(
    save_pred = TRUE,
    verbose = TRUE,
    allow_par = FALSE
  )
)

# Save tuning results
saveRDS(
  lasso_easy_tuned,
  "data/checkpoints/lasso_easy_tuned.rds"
)

# Display cross-validation results
collect_metrics(lasso_easy_tuned)



# ============================================================
# PHASE 4 - STEP 20C
# Evaluate Lasso Regression - Easy in Days
# ============================================================

library(tidymodels)

# 1. Check for cross-validation errors
print(collect_notes(lasso_easy_tuned), n = 20)

# 2. Collect saved cross-validation predictions
lasso_easy_predictions <- collect_predictions(
  lasso_easy_tuned
)

# 3. Convert log-duration predictions back into days
lasso_easy_predictions <- lasso_easy_predictions |>
  mutate(
    actual_days = expm1(log_duration_days),
    predicted_days = expm1(.pred)
  )

# 4. Calculate metrics for each penalty and fold
lasso_easy_fold_metrics <- lasso_easy_predictions |>
  group_by(penalty, id) |>
  summarise(
    MAE_days = mae_vec(actual_days, predicted_days),
    RMSE_days = rmse_vec(actual_days, predicted_days),
    R_squared = rsq_vec(actual_days, predicted_days),
    .groups = "drop"
  )

# 5. Average metrics across the five folds
lasso_easy_day_metrics <- lasso_easy_fold_metrics |>
  group_by(penalty) |>
  summarise(
    MAE_days = mean(MAE_days),
    RMSE_days = mean(RMSE_days),
    R_squared = mean(R_squared),
    .groups = "drop"
  ) |>
  arrange(MAE_days)

# 6. Display all penalty results
print(lasso_easy_day_metrics, n = 10)

# 7. Save day-scale evaluation checkpoint
saveRDS(
  lasso_easy_day_metrics,
  "data/checkpoints/lasso_easy_day_metrics.rds"
)


# ============================================================
# PHASE 4 - STEP 20D
# Finalize and Fit Lasso Regression - Easy
# ============================================================

library(tidymodels)

# 1. Select the penalty with lowest day-scale MAE
best_lasso_easy <- lasso_easy_day_metrics |>
  arrange(MAE_days) |>
  slice(1) |>
  select(penalty)

print(best_lasso_easy)

# 2. Finalize the Lasso + Easy workflow
final_lasso_easy <- finalize_workflow(
  workflow_lasso_easy,
  best_lasso_easy
)

# 3. Fit on the complete training dataset
fitted_lasso_easy <- final_lasso_easy |>
  fit(data = case_train)

# 4. Save fitted model checkpoint
saveRDS(
  fitted_lasso_easy,
  "data/checkpoints/fitted_lasso_easy.rds"
)

# 5. Verify checkpoint
file.exists(
  "data/checkpoints/fitted_lasso_easy.rds"
)

# ============================================================
# PHASE 4 - STEP 21A
# Tune Lasso Regression - Medium Recipe
# ============================================================

library(tidymodels)
library(glmnet)

# Restore the corrected Medium workflow if needed
if (!exists("workflow_lasso_medium")) {
  workflow_lasso_medium <- readRDS(
    "data/checkpoints/workflow_lasso_medium_fixed.rds"
  )
}

# Ensure we are using the corrected workflow
workflow_lasso_medium <- readRDS(
  "data/checkpoints/workflow_lasso_medium_fixed.rds"
)

# Restore folds and penalty grid if needed
if (!exists("case_folds")) {
  case_folds <- readRDS(
    "data/checkpoints/case_folds.rds"
  )
}

if (!exists("ridge_grid")) {
  ridge_grid <- readRDS(
    "data/checkpoints/ridge_penalty_grid.rds"
  )
}

set.seed(681)

# Tune Lasso + Medium
lasso_medium_tuned <- tune_grid(
  workflow_lasso_medium,
  resamples = case_folds,
  grid = ridge_grid,
  metrics = metric_set(mae, rmse, rsq),
  control = control_grid(
    save_pred = TRUE,
    verbose = TRUE,
    allow_par = FALSE
  )
)

# Save tuning results
saveRDS(
  lasso_medium_tuned,
  "data/checkpoints/lasso_medium_tuned.rds"
)

# Display cross-validation results
collect_metrics(lasso_medium_tuned)



# ============================================================
# PHASE 4 - STEP 21B
# Evaluate Lasso Regression - Medium in Days
# ============================================================

library(tidymodels)

# 1. Check for tuning warnings or errors
print(collect_notes(lasso_medium_tuned), n = 20)

# 2. Collect cross-validation predictions
lasso_medium_predictions <- collect_predictions(
  lasso_medium_tuned
)

# 3. Convert log-duration predictions back to days
lasso_medium_predictions <- lasso_medium_predictions |>
  mutate(
    actual_days = expm1(log_duration_days),
    predicted_days = expm1(.pred)
  )

# 4. Calculate metrics for each penalty and fold
lasso_medium_fold_metrics <- lasso_medium_predictions |>
  group_by(penalty, id) |>
  summarise(
    MAE_days = mae_vec(actual_days, predicted_days),
    RMSE_days = rmse_vec(actual_days, predicted_days),
    R_squared = rsq_vec(actual_days, predicted_days),
    .groups = "drop"
  )

# 5. Average results across five folds
lasso_medium_day_metrics <- lasso_medium_fold_metrics |>
  group_by(penalty) |>
  summarise(
    MAE_days = mean(MAE_days),
    RMSE_days = mean(RMSE_days),
    R_squared = mean(R_squared),
    .groups = "drop"
  ) |>
  arrange(MAE_days)

# 6. Display results
print(lasso_medium_day_metrics, n = 10)

# 7. Save evaluation checkpoint
saveRDS(
  lasso_medium_day_metrics,
  "data/checkpoints/lasso_medium_day_metrics.rds"
)


# ============================================================
# PHASE 4 - STEP 21C
# Finalize and Fit Lasso Regression - Medium
# ============================================================

library(tidymodels)

# 1. Select penalty with lowest day-scale MAE
best_lasso_medium <- lasso_medium_day_metrics |>
  arrange(MAE_days) |>
  slice(1) |>
  select(penalty)

print(best_lasso_medium)

# 2. Finalize the corrected Medium workflow
final_lasso_medium <- finalize_workflow(
  workflow_lasso_medium,
  best_lasso_medium
)

# 3. Fit using the complete training dataset
fitted_lasso_medium <- final_lasso_medium |>
  fit(data = case_train)

# 4. Save fitted model checkpoint
saveRDS(
  fitted_lasso_medium,
  "data/checkpoints/fitted_lasso_medium.rds"
)

# 5. Verify checkpoint
file.exists(
  "data/checkpoints/fitted_lasso_medium.rds"
)



# ============================================================
# PHASE 4 - STEP 22A
# Tune Lasso Regression - Hard Recipe
# ============================================================

library(tidymodels)
library(glmnet)

# Load corrected Lasso + Hard workflow
workflow_lasso_hard <- readRDS(
  "data/checkpoints/workflow_lasso_hard_fixed.rds"
)

# Restore CV folds and penalty grid if necessary
if (!exists("case_folds")) {
  case_folds <- readRDS(
    "data/checkpoints/case_folds.rds"
  )
}

if (!exists("ridge_grid")) {
  ridge_grid <- readRDS(
    "data/checkpoints/ridge_penalty_grid.rds"
  )
}

set.seed(681)

# Tune Lasso + Hard
lasso_hard_tuned <- tune_grid(
  workflow_lasso_hard,
  resamples = case_folds,
  grid = ridge_grid,
  metrics = metric_set(mae, rmse, rsq),
  control = control_grid(
    save_pred = TRUE,
    verbose = TRUE,
    allow_par = FALSE
  )
)

# Save tuning results
saveRDS(
  lasso_hard_tuned,
  "data/checkpoints/lasso_hard_tuned.rds"
)

# Display cross-validation results
collect_metrics(lasso_hard_tuned)



# ============================================================
# PHASE 4 - STEP 22C
# EVALUATE LASSO REGRESSION - HARD IN DAYS
# ============================================================

library(tidymodels)

# 1. Load saved tuning results
lasso_hard_tuned <- readRDS(
  "data/checkpoints/lasso_hard_tuned.rds"
)

# 2. Check tuning warnings and errors
print(collect_notes(lasso_hard_tuned), n = 20)

# 3. Collect cross-validation predictions
lasso_hard_predictions <- collect_predictions(
  lasso_hard_tuned
)

# 4. Convert log predictions back to actual days
lasso_hard_predictions <- lasso_hard_predictions |>
  mutate(
    actual_days = expm1(log_duration_days),
    predicted_days = expm1(.pred)
  )

# 5. Calculate metrics for each penalty and fold
lasso_hard_fold_metrics <- lasso_hard_predictions |>
  group_by(penalty, id) |>
  summarise(
    MAE_days = mae_vec(actual_days, predicted_days),
    RMSE_days = rmse_vec(actual_days, predicted_days),
    R_squared = rsq_vec(actual_days, predicted_days),
    .groups = "drop"
  )

# 6. Average metrics across five folds
lasso_hard_day_metrics <- lasso_hard_fold_metrics |>
  group_by(penalty) |>
  summarise(
    MAE_days = mean(MAE_days),
    RMSE_days = mean(RMSE_days),
    R_squared = mean(R_squared),
    .groups = "drop"
  ) |>
  arrange(MAE_days)

# 7. Display results
print(lasso_hard_day_metrics, n = 10)

# 8. Save evaluation checkpoint
saveRDS(
  lasso_hard_day_metrics,
  "data/checkpoints/lasso_hard_day_metrics.rds"
)

# 9. Verify checkpoint
file.exists(
  "data/checkpoints/lasso_hard_day_metrics.rds"
)


# ============================================================
# PHASE 4 - STEP 22D
# FINALIZE AND FIT LASSO REGRESSION - HARD
# ============================================================

library(tidymodels)

# 1. Select the penalty with lowest day-scale MAE
best_lasso_hard <- lasso_hard_day_metrics |>
  arrange(MAE_days) |>
  slice(1) |>
  select(penalty)

print(best_lasso_hard)

# 2. Load the corrected Hard workflow
workflow_lasso_hard <- readRDS(
  "data/checkpoints/workflow_lasso_hard_fixed.rds"
)

# 3. Finalize the workflow
final_lasso_hard <- finalize_workflow(
  workflow_lasso_hard,
  best_lasso_hard
)

# 4. Fit on the complete training dataset
fitted_lasso_hard <- final_lasso_hard |>
  fit(data = case_train)

# 5. Save fitted model checkpoint
saveRDS(
  fitted_lasso_hard,
  "data/checkpoints/fitted_lasso_hard.rds"
)

# 6. Verify checkpoint
file.exists(
  "data/checkpoints/fitted_lasso_hard.rds"
)





# ============================================================
# PHASE 4 - STEP 23A
# RESTORE LASSO + EXPERIMENTAL SETUP
# ============================================================

library(tidymodels)
library(glmnet)

# 1. Load corrected Experimental workflow
workflow_lasso_experimental <- readRDS(
  "data/checkpoints/workflow_lasso_experimental_fixed.rds"
)

# 2. Load Experimental cross-validation folds
experimental_folds <- readRDS(
  "data/checkpoints/experimental_folds.rds"
)

# 3. Load penalty grid
ridge_grid <- readRDS(
  "data/checkpoints/ridge_penalty_grid.rds"
)

# 4. Verify workflow parameters
extract_parameter_set_dials(workflow_lasso_experimental)

# 5. Verify number of folds and penalty values
cat("CV folds:", nrow(experimental_folds), "\n")
cat("Penalty values:", nrow(ridge_grid), "\n")

# 6. Verify fitted Lasso + Hard checkpoint
file.exists(
  "data/checkpoints/fitted_lasso_hard.rds"
)



# ============================================================
# PHASE 4 - STEP 23A
# RESTORE LASSO + EXPERIMENTAL SETUP
# ============================================================

library(tidymodels)
library(glmnet)

# 1. Load corrected Experimental workflow
workflow_lasso_experimental <- readRDS(
  "data/checkpoints/workflow_lasso_experimental_fixed.rds"
)

# 2. Load Experimental cross-validation folds
experimental_folds <- readRDS(
  "data/checkpoints/experimental_folds.rds"
)

# 3. Load penalty grid
ridge_grid <- readRDS(
  "data/checkpoints/ridge_penalty_grid.rds"
)

# 4. Verify workflow parameters
extract_parameter_set_dials(workflow_lasso_experimental)

# 5. Verify number of folds and penalty values
cat("CV folds:", nrow(experimental_folds), "\n")
cat("Penalty values:", nrow(ridge_grid), "\n")

# 6. Verify fitted Lasso + Hard checkpoint
file.exists(
  "data/checkpoints/fitted_lasso_hard.rds"
)




# ============================================================
# PHASE 4 - STEP 23B
# TUNE LASSO REGRESSION - EXPERIMENTAL
# ============================================================

library(tidymodels)
library(glmnet)

# 1. Tune using the saved Experimental folds
set.seed(681)

lasso_experimental_tuned <- tune_grid(
  workflow_lasso_experimental,
  resamples = experimental_folds,
  grid = ridge_grid,
  metrics = metric_set(mae, rmse, rsq),
  control = control_grid(
    save_pred = TRUE,
    verbose = TRUE,
    allow_par = FALSE
  )
)

# 2. Save tuning checkpoint
saveRDS(
  lasso_experimental_tuned,
  "data/checkpoints/lasso_experimental_tuned.rds"
)

# 3. Check tuning warnings or errors
print(collect_notes(lasso_experimental_tuned), n = 20)

# 4. Display cross-validation metrics
collect_metrics(lasso_experimental_tuned)

# 5. Verify checkpoint
file.exists(
  "data/checkpoints/lasso_experimental_tuned.rds"
)






# ============================================================
# PHASE 4 - STEP 23C
# EVALUATE LASSO + EXPERIMENTAL IN DAYS
# ============================================================

library(tidymodels)

# 1. Load saved tuning results
lasso_experimental_tuned <- readRDS(
  "data/checkpoints/lasso_experimental_tuned.rds"
)

# 2. Collect cross-validation predictions
lasso_experimental_predictions <- collect_predictions(
  lasso_experimental_tuned
)

# 3. Convert log predictions back to days
lasso_experimental_predictions <-
  lasso_experimental_predictions |>
  mutate(
    actual_days = expm1(log_duration_days),
    predicted_days = expm1(.pred)
  )

# 4. Calculate metrics for each penalty and fold
lasso_experimental_fold_metrics <-
  lasso_experimental_predictions |>
  group_by(penalty, id) |>
  summarise(
    MAE_days = mae_vec(actual_days, predicted_days),
    RMSE_days = rmse_vec(actual_days, predicted_days),
    R_squared = rsq_vec(actual_days, predicted_days),
    .groups = "drop"
  )

# 5. Average metrics across five folds
lasso_experimental_day_metrics <-
  lasso_experimental_fold_metrics |>
  group_by(penalty) |>
  summarise(
    MAE_days = mean(MAE_days),
    RMSE_days = mean(RMSE_days),
    R_squared = mean(R_squared),
    .groups = "drop"
  ) |>
  arrange(MAE_days)

# 6. Display all penalty results
print(lasso_experimental_day_metrics, n = 10)

# 7. Save evaluation checkpoint
saveRDS(
  lasso_experimental_day_metrics,
  "data/checkpoints/lasso_experimental_day_metrics.rds"
)

# 8. Verify checkpoint
file.exists(
  "data/checkpoints/lasso_experimental_day_metrics.rds"
)






# ============================================================
# PHASE 4 - STEP 23D
# FINALIZE AND FIT LASSO + EXPERIMENTAL
# ============================================================

library(tidymodels)

# 1. Load saved day-scale evaluation metrics
lasso_experimental_day_metrics <- readRDS(
  "data/checkpoints/lasso_experimental_day_metrics.rds"
)

# 2. Select penalty with lowest MAE in days
best_lasso_experimental <- lasso_experimental_day_metrics |>
  arrange(MAE_days) |>
  slice(1) |>
  select(penalty)

print(best_lasso_experimental)

# 3. Load corrected Experimental workflow
workflow_lasso_experimental <- readRDS(
  "data/checkpoints/workflow_lasso_experimental_fixed.rds"
)

# 4. Load Experimental training sample
case_train_experimental <- readRDS(
  "data/checkpoints/case_train_experimental_100k.rds"
)

# 5. Finalize workflow using best penalty
final_lasso_experimental <- finalize_workflow(
  workflow_lasso_experimental,
  best_lasso_experimental
)

# 6. Fit model on Experimental training sample
fitted_lasso_experimental <- final_lasso_experimental |>
  fit(data = case_train_experimental)

# 7. Save fitted model
saveRDS(
  fitted_lasso_experimental,
  "data/checkpoints/fitted_lasso_experimental.rds"
)

# 8. Verify checkpoint
file.exists(
  "data/checkpoints/fitted_lasso_experimental.rds"
)


# ============================================================
# PHASE 5 - STEP 24A
# VERIFY DECISION TREE SETUP
# ============================================================

library(tidymodels)

# 1. Load saved workflows
all_workflows <- readRDS(
  "data/checkpoints/all_workflows.rds"
)

# 2. Display available workflow names
names(all_workflows)

# 3. Load original training split
case_split <- readRDS(
  "data/checkpoints/case_split.rds"
)

case_train <- training(case_split)

# 4. Load Experimental training sample
case_train_experimental <- readRDS(
  "data/checkpoints/case_train_experimental_100k.rds"
)

# 5. Check training dataset sizes
cat("Full training rows:", nrow(case_train), "\n")
cat("Experimental training rows:",
    nrow(case_train_experimental), "\n")

# 6. Verify required checkpoints
file.exists(
  "data/checkpoints/fitted_lasso_experimental.rds"
)

file.exists(
  "data/checkpoints/case_folds.rds"
)

file.exists(
  "data/checkpoints/experimental_folds.rds"
)


# ============================================================
# PHASE 5 - STEP 24B (CONTINUED)
# VERIFY SAVED DECISION TREE WORKFLOW
# ============================================================

library(tidymodels)

# 1. Retrieve existing Decision Tree + Easy workflow
workflow_tree_easy <- all_workflows[["tree_easy"]]

# 2. Extract its model specification
model_tree <- extract_spec_parsnip(
  workflow_tree_easy
)

# 3. Display the model specification
print(model_tree)

# 4. Display tunable parameters
extract_parameter_set_dials(
  workflow_tree_easy
)

# 5. Verify workflow exists
inherits(workflow_tree_easy, "workflow")






# ============================================================
# PHASE 5 - STEP 24C
# CREATE DECISION TREE TUNING GRID
# ============================================================

library(tidymodels)

# 1. Create a small tuning grid
tree_grid <- tidyr::crossing(
  tree_depth = c(5L, 10L, 15L),
  min_n = c(20L, 100L),
  cost_complexity = c(0.0001, 0.001)
)

# 2. Display tuning configurations
print(tree_grid, n = 12)

# 3. Confirm number of configurations
cat("Tuning combinations:", nrow(tree_grid), "\n")

# 4. Save grid for all four Decision Tree recipes
saveRDS(
  tree_grid,
  "data/checkpoints/tree_tuning_grid.rds"
)

# 5. Verify checkpoint
file.exists(
  "data/checkpoints/tree_tuning_grid.rds"
)


# ============================================================
# PHASE 5 - STEP 24D
# TUNE DECISION TREE + EASY
# ============================================================

library(tidymodels)
library(rpart)

# 1. Load existing workflow
workflow_tree_easy <- all_workflows[["tree_easy"]]

# 2. Load saved cross-validation folds
case_folds <- readRDS(
  "data/checkpoints/case_folds.rds"
)

# 3. Load saved tuning grid
tree_grid <- readRDS(
  "data/checkpoints/tree_tuning_grid.rds"
)

# 4. Tune Decision Tree + Easy
set.seed(681)

tree_easy_tuned <- tune_grid(
  workflow_tree_easy,
  resamples = case_folds,
  grid = tree_grid,
  metrics = metric_set(mae, rmse, rsq),
  control = control_grid(
    save_pred = TRUE,
    verbose = TRUE,
    allow_par = FALSE
  )
)

# 5. Save tuning results
saveRDS(
  tree_easy_tuned,
  "data/checkpoints/tree_easy_tuned.rds"
)

# 6. Check warnings and errors
print(collect_notes(tree_easy_tuned), n = 20)

# 7. Display cross-validation results
collect_metrics(tree_easy_tuned)

# 8. Verify checkpoint
file.exists(
  "data/checkpoints/tree_easy_tuned.rds"
)


# Check Decision Tree + Easy tuning results

print(collect_notes(tree_easy_tuned), n = 20)

print(collect_metrics(tree_easy_tuned), n = 36)

# Confirm saved checkpoint
file.exists(
  "data/checkpoints/tree_easy_tuned.rds"
)


# ============================================================
# PHASE 5 - STEP 24E
# EVALUATE DECISION TREE + EASY IN ACTUAL DAYS
# ============================================================

library(tidymodels)

# 1. Load saved tuning results
tree_easy_tuned <- readRDS(
  "data/checkpoints/tree_easy_tuned.rds"
)

# 2. Check tuning warnings/errors
print(collect_notes(tree_easy_tuned), n = 20)

# 3. Collect cross-validation predictions
tree_easy_predictions <- collect_predictions(
  tree_easy_tuned
)

# 4. Convert log predictions back to days
tree_easy_predictions <- tree_easy_predictions |>
  mutate(
    actual_days = expm1(log_duration_days),
    predicted_days = expm1(.pred)
  )

# 5. Calculate metrics for each fold and configuration
tree_easy_fold_metrics <- tree_easy_predictions |>
  group_by(
    tree_depth,
    min_n,
    cost_complexity,
    id
  ) |>
  summarise(
    MAE_days = mae_vec(
      actual_days, predicted_days
    ),
    RMSE_days = rmse_vec(
      actual_days, predicted_days
    ),
    R_squared = rsq_vec(
      actual_days, predicted_days
    ),
    .groups = "drop"
  )

# 6. Average metrics across five folds
tree_easy_day_metrics <- tree_easy_fold_metrics |>
  group_by(
    tree_depth,
    min_n,
    cost_complexity
  ) |>
  summarise(
    MAE_days = mean(MAE_days),
    RMSE_days = mean(RMSE_days),
    R_squared = mean(R_squared, na.rm = TRUE),
    .groups = "drop"
  ) |>
  arrange(MAE_days)

# 7. Display all 12 configurations
print(tree_easy_day_metrics, n = 12)

# 8. Save checkpoint
saveRDS(
  tree_easy_day_metrics,
  "data/checkpoints/tree_easy_day_metrics.rds"
)

# 9. Verify checkpoint
file.exists(
  "data/checkpoints/tree_easy_day_metrics.rds"
)


# ============================================================
# PHASE 5 - STEP 24F
# FINALIZE AND FIT DECISION TREE + EASY
# ============================================================

library(tidymodels)

# 1. Load saved day-scale evaluation metrics
tree_easy_day_metrics <- readRDS(
  "data/checkpoints/tree_easy_day_metrics.rds"
)

# 2. Select best configuration by MAE
# Use RMSE as secondary criterion and larger min_n
# as the tie-breaker if performance is identical.
best_tree_easy <- tree_easy_day_metrics |>
  arrange(
    MAE_days,
    RMSE_days,
    desc(min_n)
  ) |>
  slice(1) |>
  select(tree_depth, min_n, cost_complexity)

print(best_tree_easy)

# 3. Load original workflows
all_workflows <- readRDS(
  "data/checkpoints/all_workflows.rds"
)

workflow_tree_easy <- all_workflows[["tree_easy"]]

# 4. Load full training dataset
case_split <- readRDS(
  "data/checkpoints/case_split.rds"
)

case_train <- training(case_split)

# 5. Finalize the workflow
final_tree_easy <- finalize_workflow(
  workflow_tree_easy,
  best_tree_easy
)

# 6. Fit using full training dataset
fitted_tree_easy <- final_tree_easy |>
  fit(data = case_train)

# 7. Save fitted model
saveRDS(
  fitted_tree_easy,
  "data/checkpoints/fitted_tree_easy.rds"
)

# 8. Verify checkpoint
file.exists(
  "data/checkpoints/fitted_tree_easy.rds"
)





# ============================================================
# PHASE 5 - STEP 25A
# PREPARE DECISION TREE + MEDIUM
# ============================================================

library(tidymodels)
library(rpart)

# 1. Load corrected Medium workflow
workflow_tree_medium <- readRDS(
  "data/checkpoints/workflow_tree_medium_fixed.rds"
)

# 2. Load saved cross-validation folds
case_folds <- readRDS(
  "data/checkpoints/case_folds.rds"
)

# 3. Load Decision Tree tuning grid
tree_grid <- readRDS(
  "data/checkpoints/tree_tuning_grid.rds"
)

# 4. Verify model specification
extract_spec_parsnip(workflow_tree_medium)

# 5. Verify tuning parameters
extract_parameter_set_dials(workflow_tree_medium)

# 6. Verify folds and tuning configurations
cat("Cross-validation folds:", nrow(case_folds), "\n")
cat("Tuning combinations:", nrow(tree_grid), "\n")

# 7. Verify previous fitted model
file.exists(
  "data/checkpoints/fitted_tree_easy.rds"
)

# 8. Verify Medium workflow
inherits(workflow_tree_medium, "workflow")



# ============================================================
# PHASE 5 - STEP 25B (REVISED)
# DECISION TREE + MEDIUM - 100K TRAINING SAMPLE
# ============================================================

library(tidymodels)
library(rpart)

# 1. Load corrected Medium workflow
workflow_tree_medium <- readRDS(
  "data/checkpoints/workflow_tree_medium_fixed.rds"
)

# 2. Load Experimental training subset
case_train_experimental <- readRDS(
  "data/checkpoints/case_train_experimental_100k.rds"
)

# 3. Load existing 5-fold CV for the 100K sample
experimental_folds <- readRDS(
  "data/checkpoints/experimental_folds.rds"
)

# 4. Load existing Decision Tree tuning grid
tree_grid <- readRDS(
  "data/checkpoints/tree_tuning_grid.rds"
)

# 5. Verify sample size and tuning configuration
cat(
  "Training sample:",
  nrow(case_train_experimental),
  "\n"
)

cat(
  "Cross-validation folds:",
  nrow(experimental_folds),
  "\n"
)

cat(
  "Tuning configurations:",
  nrow(tree_grid),
  "\n"
)

# 6. Tune Decision Tree + Medium
set.seed(681)

tree_medium_tuned <- tune_grid(
  workflow_tree_medium,
  resamples = experimental_folds,
  grid = tree_grid,
  metrics = metric_set(mae, rmse, rsq),
  control = control_grid(
    save_pred = TRUE,
    verbose = TRUE,
    allow_par = FALSE
  )
)

# 7. Save tuning checkpoint
saveRDS(
  tree_medium_tuned,
  "data/checkpoints/tree_medium_tuned_100k.rds"
)

# 8. Check warnings/errors
print(collect_notes(tree_medium_tuned), n = 20)

# 9. Display tuning results
print(collect_metrics(tree_medium_tuned), n = 36)

# 10. Verify checkpoint
file.exists(
  "data/checkpoints/tree_medium_tuned_100k.rds"
)


# ============================================================
# PHASE 5 - STEP 25C
# EVALUATE DECISION TREE + MEDIUM (100K)
# ============================================================

library(tidymodels)

# 1. Load saved tuning results
tree_medium_tuned <- readRDS(
  "data/checkpoints/tree_medium_tuned_100k.rds"
)

# 2. Check tuning warnings/errors
print(collect_notes(tree_medium_tuned), n = 20)

# 3. Collect cross-validation predictions
tree_medium_predictions <- collect_predictions(
  tree_medium_tuned
)

# 4. Convert predictions to actual days
tree_medium_predictions <- tree_medium_predictions |>
  mutate(
    actual_days = expm1(log_duration_days),
    predicted_days = expm1(.pred)
  )

# 5. Calculate metrics for each fold and configuration
tree_medium_fold_metrics <- tree_medium_predictions |>
  group_by(
    tree_depth,
    min_n,
    cost_complexity,
    id
  ) |>
  summarise(
    MAE_days = mae_vec(actual_days, predicted_days),
    RMSE_days = rmse_vec(actual_days, predicted_days),
    R_squared = rsq_vec(actual_days, predicted_days),
    .groups = "drop"
  )

# 6. Average metrics across five folds
tree_medium_day_metrics <- tree_medium_fold_metrics |>
  group_by(
    tree_depth,
    min_n,
    cost_complexity
  ) |>
  summarise(
    MAE_days = mean(MAE_days),
    RMSE_days = mean(RMSE_days),
    R_squared = mean(R_squared, na.rm = TRUE),
    .groups = "drop"
  ) |>
  arrange(MAE_days)

# 7. Display all 12 configurations
print(tree_medium_day_metrics, n = 12)

# 8. Save evaluation checkpoint
saveRDS(
  tree_medium_day_metrics,
  "data/checkpoints/tree_medium_day_metrics_100k.rds"
)

# 9. Verify checkpoint
file.exists(
  "data/checkpoints/tree_medium_day_metrics_100k.rds"
)




# ============================================================
# PHASE 5 - STEP 25D
# FINALIZE AND FIT DECISION TREE + MEDIUM (100K)
# ============================================================

library(tidymodels)

# 1. Load saved day-scale metrics
tree_medium_day_metrics <- readRDS(
  "data/checkpoints/tree_medium_day_metrics_100k.rds"
)

# 2. Select best hyperparameters
best_tree_medium <- tree_medium_day_metrics |>
  arrange(MAE_days, RMSE_days, desc(min_n)) |>
  slice(1) |>
  select(tree_depth, min_n, cost_complexity)

print(best_tree_medium)

# 3. Load corrected Medium workflow
workflow_tree_medium <- readRDS(
  "data/checkpoints/workflow_tree_medium_fixed.rds"
)

# 4. Load 100K training subset
case_train_experimental <- readRDS(
  "data/checkpoints/case_train_experimental_100k.rds"
)

# 5. Finalize workflow
final_tree_medium <- finalize_workflow(
  workflow_tree_medium,
  best_tree_medium
)

# 6. Fit final model
fitted_tree_medium <- final_tree_medium |>
  fit(data = case_train_experimental)

# 7. Save fitted model
saveRDS(
  fitted_tree_medium,
  "data/checkpoints/fitted_tree_medium.rds"
)

# 8. Verify checkpoint
file.exists(
  "data/checkpoints/fitted_tree_medium.rds"
)



# ============================================================
# PHASE 5 - STEP 26A
# PREPARE DECISION TREE + HARD (100K)
# ============================================================

library(tidymodels)
library(rpart)

# 1. Load corrected Hard workflow
workflow_tree_hard <- readRDS(
  "data/checkpoints/workflow_tree_hard_fixed.rds"
)

# 2. Load 100K training subset
case_train_experimental <- readRDS(
  "data/checkpoints/case_train_experimental_100k.rds"
)

# 3. Load 100K cross-validation folds
experimental_folds <- readRDS(
  "data/checkpoints/experimental_folds.rds"
)

# 4. Load Decision Tree tuning grid
tree_grid <- readRDS(
  "data/checkpoints/tree_tuning_grid.rds"
)

# 5. Verify model specification
extract_spec_parsnip(workflow_tree_hard)

# 6. Verify tuning parameters
extract_parameter_set_dials(workflow_tree_hard)

# 7. Verify sample size, folds and grid
cat(
  "Training sample:",
  nrow(case_train_experimental), "\n"
)

cat(
  "Cross-validation folds:",
  nrow(experimental_folds), "\n"
)

cat(
  "Tuning configurations:",
  nrow(tree_grid), "\n"
)

# 8. Verify previous fitted model
file.exists(
  "data/checkpoints/fitted_tree_medium.rds"
)

# 9. Verify Hard workflow
inherits(workflow_tree_hard, "workflow")




# ============================================================
# PHASE 5 - STEP 26D
# EVALUATE DECISION TREE + HARD IN DAYS
# MEMORY-EFFICIENT APPROACH
# ============================================================

library(tidymodels)

# 1. Load saved tuning results
tree_hard_tuned <- readRDS(
  "data/checkpoints/tree_hard_tuned_100k.rds"
)

# 2. Calculate metrics one fold at a time
tree_hard_fold_metrics <- purrr::map2_dfr(
  tree_hard_tuned$.predictions,
  tree_hard_tuned$id,
  function(pred, fold_id) {

    pred <- pred |>
      mutate(
        actual_days = expm1(log_duration_days),
        predicted_days = expm1(.pred)
      )

    pred |>
      group_by(
        tree_depth,
        min_n,
        cost_complexity
      ) |>
      summarise(
        id = fold_id,
        MAE_days = mae_vec(
          actual_days, predicted_days
        ),
        RMSE_days = rmse_vec(
          actual_days, predicted_days
        ),
        R_squared = rsq_vec(
          actual_days, predicted_days
        ),
        .groups = "drop"
      )
  }
)

# 3. Average metrics across five folds
tree_hard_day_metrics <- tree_hard_fold_metrics |>
  group_by(
    tree_depth,
    min_n,
    cost_complexity
  ) |>
  summarise(
    MAE_days = mean(MAE_days),
    RMSE_days = mean(RMSE_days),
    R_squared = mean(R_squared, na.rm = TRUE),
    .groups = "drop"
  ) |>
  arrange(MAE_days)

# 4. Display all configurations
print(tree_hard_day_metrics, n = 12)

# 5. Save evaluation checkpoint
saveRDS(
  tree_hard_day_metrics,
  "data/checkpoints/tree_hard_day_metrics_100k.rds"
)

# 6. Verify checkpoint
file.exists(
  "data/checkpoints/tree_hard_day_metrics_100k.rds"
)


# ============================================================
# PHASE 5 - STEP 26E
# FINALIZE AND FIT DECISION TREE + HARD (100K)
# ============================================================

library(tidymodels)

# 1. Load saved day-scale metrics
tree_hard_day_metrics <- readRDS(
  "data/checkpoints/tree_hard_day_metrics_100k.rds"
)

# 2. Select best hyperparameters
best_tree_hard <- tree_hard_day_metrics |>
  arrange(MAE_days, RMSE_days, desc(min_n)) |>
  slice(1) |>
  select(tree_depth, min_n, cost_complexity)

print(best_tree_hard)

# 3. Load corrected Hard workflow
workflow_tree_hard <- readRDS(
  "data/checkpoints/workflow_tree_hard_fixed.rds"
)

# 4. Load 100K training subset
case_train_experimental <- readRDS(
  "data/checkpoints/case_train_experimental_100k.rds"
)

# 5. Finalize workflow
final_tree_hard <- finalize_workflow(
  workflow_tree_hard,
  best_tree_hard
)

# 6. Fit final model
fitted_tree_hard <- final_tree_hard |>
  fit(data = case_train_experimental)

# 7. Save fitted model
saveRDS(
  fitted_tree_hard,
  "data/checkpoints/fitted_tree_hard.rds"
)

# 8. Verify checkpoint
file.exists(
  "data/checkpoints/fitted_tree_hard.rds"
)






# ============================================================
# PHASE 5 - STEP 27A
# PREPARE DECISION TREE + EXPERIMENTAL (100K)
# ============================================================

library(tidymodels)
library(rpart)

# 1. Load corrected Experimental workflow
workflow_tree_experimental <- readRDS(
  "data/checkpoints/workflow_tree_experimental_fixed.rds"
)

# 2. Load Experimental training subset
case_train_experimental <- readRDS(
  "data/checkpoints/case_train_experimental_100k.rds"
)

# 3. Load Experimental cross-validation folds
experimental_folds <- readRDS(
  "data/checkpoints/experimental_folds.rds"
)

# 4. Load existing Decision Tree tuning grid
tree_grid <- readRDS(
  "data/checkpoints/tree_tuning_grid.rds"
)

# 5. Verify model specification
extract_spec_parsnip(workflow_tree_experimental)

# 6. Verify tuning parameters
extract_parameter_set_dials(workflow_tree_experimental)

# 7. Verify sample size, folds and grid
cat(
  "Training sample:",
  nrow(case_train_experimental), "\n"
)

cat(
  "Cross-validation folds:",
  nrow(experimental_folds), "\n"
)

cat(
  "Tuning configurations:",
  nrow(tree_grid), "\n"
)

# 8. Verify previous fitted model
file.exists(
  "data/checkpoints/fitted_tree_hard.rds"
)

# 9. Verify Experimental workflow
inherits(workflow_tree_experimental, "workflow")




# ============================================================
# PHASE 5 - STEP 27B
# TUNE DECISION TREE + EXPERIMENTAL (100K)
# ============================================================

library(tidymodels)
library(rpart)

# 1. Load corrected Experimental workflow
workflow_tree_experimental <- readRDS(
  "data/checkpoints/workflow_tree_experimental_fixed.rds"
)

# 2. Load 100K cross-validation folds
experimental_folds <- readRDS(
  "data/checkpoints/experimental_folds.rds"
)

# 3. Load existing Decision Tree tuning grid
tree_grid <- readRDS(
  "data/checkpoints/tree_tuning_grid.rds"
)

# 4. Tune Decision Tree + Experimental
set.seed(681)

tree_experimental_tuned <- tune_grid(
  workflow_tree_experimental,
  resamples = experimental_folds,
  grid = tree_grid,
  metrics = metric_set(mae, rmse, rsq),
  control = control_grid(
    save_pred = TRUE,
    verbose = TRUE,
    allow_par = FALSE
  )
)

# 5. Save tuning checkpoint
saveRDS(
  tree_experimental_tuned,
  "data/checkpoints/tree_experimental_tuned_100k.rds"
)

# 6. Check tuning warnings/errors
print(
  collect_notes(tree_experimental_tuned),
  n = 20
)

# 7. Display cross-validation metrics
print(
  collect_metrics(tree_experimental_tuned),
  n = 36
)

# 8. Verify checkpoint
file.exists(
  "data/checkpoints/tree_experimental_tuned_100k.rds"
)





# ============================================================
# PHASE 5 - STEP 27C
# EVALUATE DECISION TREE + EXPERIMENTAL IN DAYS
# MEMORY-EFFICIENT APPROACH
# ============================================================

library(tidymodels)

# 1. Load saved tuning results
tree_experimental_tuned <- readRDS(
  "data/checkpoints/tree_experimental_tuned_100k.rds"
)

# 2. Calculate metrics one fold at a time
tree_experimental_fold_metrics <- purrr::map2_dfr(
  tree_experimental_tuned$.predictions,
  tree_experimental_tuned$id,
  function(pred, fold_id) {

    pred <- pred |>
      mutate(
        actual_days = expm1(log_duration_days),
        predicted_days = expm1(.pred)
      )

    pred |>
      group_by(
        tree_depth,
        min_n,
        cost_complexity
      ) |>
      summarise(
        id = fold_id,
        MAE_days = mae_vec(
          actual_days, predicted_days
        ),
        RMSE_days = rmse_vec(
          actual_days, predicted_days
        ),
        R_squared = rsq_vec(
          actual_days, predicted_days
        ),
        .groups = "drop"
      )
  }
)

# 3. Average metrics across five folds
tree_experimental_day_metrics <- tree_experimental_fold_metrics |>
  group_by(
    tree_depth,
    min_n,
    cost_complexity
  ) |>
  summarise(
    MAE_days = mean(MAE_days),
    RMSE_days = mean(RMSE_days),
    R_squared = mean(R_squared, na.rm = TRUE),
    .groups = "drop"
  ) |>
  arrange(MAE_days)

# 4. Display all 12 configurations
print(tree_experimental_day_metrics, n = 12)

# 5. Save evaluation checkpoint
saveRDS(
  tree_experimental_day_metrics,
  "data/checkpoints/tree_experimental_day_metrics_100k.rds"
)

# 6. Verify checkpoint
file.exists(
  "data/checkpoints/tree_experimental_day_metrics_100k.rds"
)


# ============================================================
# PHASE 5 - STEP 27D
# FINALIZE AND FIT DECISION TREE + EXPERIMENTAL
# ============================================================

library(tidymodels)

# 1. Load saved day-scale metrics
tree_experimental_day_metrics <- readRDS(
  "data/checkpoints/tree_experimental_day_metrics_100k.rds"
)

# 2. Select the configuration with lowest MAE
best_tree_experimental <- tree_experimental_day_metrics |>
  arrange(MAE_days, RMSE_days, desc(min_n)) |>
  slice(1) |>
  select(tree_depth, min_n, cost_complexity)

print(best_tree_experimental)

# 3. Load corrected Experimental workflow
workflow_tree_experimental <- readRDS(
  "data/checkpoints/workflow_tree_experimental_fixed.rds"
)

# 4. Load the 100K training sample
case_train_experimental <- readRDS(
  "data/checkpoints/case_train_experimental_100k.rds"
)

# 5. Finalize the workflow
final_tree_experimental <- finalize_workflow(
  workflow_tree_experimental,
  best_tree_experimental
)

# 6. Fit the final model
fitted_tree_experimental <- final_tree_experimental |>
  fit(data = case_train_experimental)

# 7. Save the fitted model
saveRDS(
  fitted_tree_experimental,
  "data/checkpoints/fitted_tree_experimental.rds"
)

# 8. Verify checkpoint
file.exists(
  "data/checkpoints/fitted_tree_experimental.rds"
)




# ============================================================
# STEP 28A - LINEAR REGRESSION + EASY RECIPE
# TEST DATA PREDICTION AND MODEL EVALUATION
# Based on OMIS 681 Week 12 class notes
# ============================================================

library(tidymodels)

# 1. Load the original train/test split
case_split <- readRDS(
  "data/checkpoints/case_split.rds"
)

case_test <- testing(case_split)

# 2. Load the previously fitted model
fitted_lm_easy <- readRDS(
  "data/checkpoints/fitted_lm_easy.rds"
)

# 3. Predict using the test dataset
lm_easy_predictions <- predict(
  fitted_lm_easy,
  new_data = case_test
) |>
  bind_cols(case_test) |>
  mutate(
    actual_days = expm1(log_duration_days),
    pred = expm1(.pred)
  )

# 4. Display actual vs predicted durations
lm_easy_predictions |>
  select(actual_days, pred) |>
  head(10)

# 5. Calculate model performance
lm_easy_test_metrics <- lm_easy_predictions |>
  metrics(
    truth = actual_days,
    estimate = pred
  ) |>
  mutate(
    model = "Linear Regression",
    recipe = "Easy"
  )

# 6. Display metrics
print(lm_easy_test_metrics)

# 7. Save predictions and metrics
saveRDS(
  lm_easy_predictions,
  "data/checkpoints/test_predictions_lm_easy.rds"
)

saveRDS(
  lm_easy_test_metrics,
  "data/checkpoints/test_metrics_lm_easy.rds"
)

# 8. Verify both checkpoints
file.exists(
  "data/checkpoints/test_predictions_lm_easy.rds"
)

file.exists(
  "data/checkpoints/test_metrics_lm_easy.rds"
)


# ============================================================
# STEP 28B.3
# CHECK CORRECTED MEDIUM WORKFLOW
# ============================================================

library(tidymodels)

# 1. Load original workflows
all_workflows <- readRDS(
  "data/checkpoints/all_workflows.rds"
)

# 2. Display corrected Medium workflow files
list.files(
  "data/checkpoints",
  pattern = "workflow.*medium.*fixed",
  full.names = TRUE
)

# 3. Inspect the saved corrected Linear Regression workflow,
# if it exists
medium_workflow_files <- list.files(
  "data/checkpoints",
  pattern = "workflow.*medium.*fixed",
  full.names = TRUE
)

for (file in medium_workflow_files) {
  cat("\nWORKFLOW:", basename(file), "\n")

  workflow_object <- readRDS(file)

  print(
    extract_recipe(
      workflow_object,
      estimated = FALSE
    )
  )
}





# ============================================================
# STEP 28B.4A
# DIAGNOSE LINEAR REGRESSION + MEDIUM
# SMALL-SAMPLE FIT
# ============================================================

library(tidymodels)

# 1. Load corrected Medium workflow
workflow_lm_medium_fixed <- readRDS(
  "data/checkpoints/workflow_lm_medium_fixed.rds"
)

# 2. Load original training data
case_split <- readRDS(
  "data/checkpoints/case_split.rds"
)

case_train <- training(case_split)

# 3. Select 10,000 training observations
set.seed(681)

case_train_small <- case_train |>
  slice_sample(n = 10000)

# 4. Fit corrected workflow on small sample
fitted_lm_medium_small <- workflow_lm_medium_fixed |>
  fit(data = case_train_small)

# 5. Verify fitted workflow
inherits(fitted_lm_medium_small, "workflow")

# 6. Free memory
rm(fitted_lm_medium_small, case_train_small)
gc()




# ============================================================
# STEP 28B.4C
# INSPECT ORIGINAL MEDIUM RECIPE DISTRICT GROUPING
# NO MODEL FITTING
# ============================================================

library(tidymodels)

# 1. Load original fitted model
fitted_lm_medium <- readRDS(
  "data/checkpoints/fitted_lm_medium.rds"
)

# 2. Extract trained recipe
medium_recipe <- extract_recipe(
  fitted_lm_medium,
  estimated = TRUE
)

# 3. Identify step_other information
other_steps <- purrr::keep(
  medium_recipe$steps,
  ~ inherits(.x, "step_other")
)

# 4. Display trained grouping information
for (step in other_steps) {
  print(step)
  str(step, max.level = 2)
}

# 5. Check original recipe's baked predictor names
cat(
  "\nNumber of trained predictors:",
  length(
    extract_mold(fitted_lm_medium)$predictors
  ),
  "\n"
)





# ============================================================
# STEP 28B.4D
# TEST TRAINED "OTHER" CATEGORY
# NO MODEL REFITTING
# ============================================================

library(tidymodels)

# 1. Load original fitted model
fitted_lm_medium <- readRDS(
  "data/checkpoints/fitted_lm_medium.rds"
)

# 2. Load original test dataset
case_split <- readRDS(
  "data/checkpoints/case_split.rds"
)

case_test <- testing(case_split)

# 3. Select only the problematic observation
test_one <- case_test |>
  slice(170707)

# 4. Create a separate diagnostic copy
test_one_check <- test_one

# 5. Replace unseen district in diagnostic copy only
test_one_check$state_district <- "other"

# 6. Test prediction
prediction_check <- tryCatch(
  predict(
    fitted_lm_medium,
    new_data = test_one_check
  ),
  error = function(e) {
    message("Prediction error: ", conditionMessage(e))
    NULL
  }
)

# 7. Display result
print(prediction_check)

cat(
  "\nPrediction successful:",
  !is.null(prediction_check),
  "\n"
)


# ============================================================
# STEP 28B.5A
# LOAD ORIGINAL LM MEDIUM MODEL
# MEMORY-SAFE RECOVERY
# ============================================================

# 1. Load only the necessary package
library(workflows)

# 2. Load the original fitted model
fitted_lm_medium <- readRDS(
  "data/checkpoints/fitted_lm_medium.rds"
)

# 3. Confirm the fitted workflow loaded
cat(
  "Model loaded successfully:",
  inherits(fitted_lm_medium, "workflow"),
  "\n"
)

# 4. Check memory after loading
gc()





# ============================================================
# STEP 28B.5B
# LINEAR REGRESSION + MEDIUM
# TEST FIRST 10,000 OBSERVATIONS
# ============================================================

library(tidymodels)

# 1. Load the original split
case_split <- readRDS(
  "data/checkpoints/case_split.rds"
)

# 2. Extract training and testing data
case_train <- training(case_split)
case_test <- testing(case_split)

# 3. Identify districts from training data
known_districts <- unique(
  as.character(case_train$state_district)
)

# 4. Release training data to save memory
rm(case_train)
gc()

# 5. Select first 10,000 test observations
test_batch <- case_test |>
  slice(1:10000)

# 6. Identify unseen districts
unseen <- !is.na(test_batch$state_district) &
  !(test_batch$state_district %in% known_districts)

# 7. Map unseen districts to existing "other" category
test_batch$state_district[unseen] <- "other"

# 8. Predict using the fitted model
batch_predictions <- predict(
  fitted_lm_medium,
  new_data = test_batch
) |>
  bind_cols(test_batch) |>
  mutate(
    actual_days = expm1(log_duration_days),
    pred = expm1(.pred)
  )

# 9. Display first 10 predictions
batch_predictions |>
  select(actual_days, pred) |>
  head(10)

# 10. Verify batch size
cat(
  "Predictions generated:",
  nrow(batch_predictions),
  "\n"
)

# 11. Check for missing predictions
cat(
  "Missing predictions:",
  sum(is.na(batch_predictions$pred)),
  "\n"
)




# ============================================================
# STEP 28B.5C
# LINEAR REGRESSION + MEDIUM
# PREDICT ALL TEST OBSERVATIONS IN BATCHES
# ============================================================

library(tidymodels)

# 1. Create folder for batch checkpoints
dir.create(
  "data/checkpoints/lm_medium_batches",
  recursive = TRUE,
  showWarnings = FALSE
)

# 2. Set batch size
batch_size <- 10000

total_rows <- nrow(case_test)
batch_starts <- seq(1, total_rows, by = batch_size)

# 3. Process one batch at a time
for (i in seq_along(batch_starts)) {

  start_row <- batch_starts[i]
  end_row <- min(start_row + batch_size - 1, total_rows)

  batch_file <- file.path(
    "data/checkpoints/lm_medium_batches",
    paste0("batch_", sprintf("%02d", i), ".rds")
  )

  # Skip batches already saved
  if (file.exists(batch_file)) {
    cat("Batch", i, "already saved. Skipping.\n")
    next
  }

  # Extract test observations
  test_batch <- case_test[start_row:end_row, ]

  # Identify unseen districts
  unseen <- !is.na(test_batch$state_district) &
    !(test_batch$state_district %in% known_districts)

  # Map unseen districts to existing "other" category
  test_batch$state_district[unseen] <- "other"

  # Generate predictions using class notes approach
  batch_predictions <- predict(
    fitted_lm_medium,
    new_data = test_batch
  ) |>
    bind_cols(test_batch) |>
    mutate(
      actual_days = expm1(log_duration_days),
      pred = expm1(.pred)
    ) |>
    select(actual_days, pred)

  # Verify predictions before saving
  stopifnot(
    nrow(batch_predictions) == end_row - start_row + 1,
    all(is.finite(batch_predictions$pred))
  )

  # Save batch checkpoint
  saveRDS(batch_predictions, batch_file)

  cat(
    "Batch", i,
    "completed:",
    start_row, "to", end_row,
    "\n"
  )

  # Free batch memory
  rm(test_batch, batch_predictions)
  gc(verbose = FALSE)
}

cat("\nAll test batches processed.\n")

# 4. Verify saved batches
batch_files <- list.files(
  "data/checkpoints/lm_medium_batches",
  pattern = "^batch_[0-9]+\\.rds$",
  full.names = TRUE
)

cat("Saved batches:", length(batch_files), "\n")




# ============================================================
# STEP 28B.5D
# LINEAR REGRESSION + MEDIUM
# COMBINE BATCHES AND CALCULATE TEST METRICS
# ============================================================

library(tidymodels)

# 1. Locate saved prediction batches
batch_dir <- "data/checkpoints/lm_medium_batches"

batch_files <- list.files(
  batch_dir,
  pattern = "^batch_[0-9]+\\.rds$",
  full.names = TRUE
) |>
  sort()

# 2. Verify all 18 batches exist
cat("Saved batches:", length(batch_files), "\n")

stopifnot(length(batch_files) == 18)

# 3. Combine predictions from all batches
lm_medium_predictions <- purrr::map_dfr(
  batch_files,
  readRDS
)

# 4. Verify total test observations
cat(
  "Total predictions:",
  nrow(lm_medium_predictions),
  "\n"
)

stopifnot(nrow(lm_medium_predictions) == 179997)

# 5. Check missing and non-finite predictions
cat(
  "Invalid predictions:",
  sum(!is.finite(lm_medium_predictions$pred)),
  "\n"
)

stopifnot(
  all(is.finite(lm_medium_predictions$pred)),
  all(is.finite(lm_medium_predictions$actual_days))
)

# 6. Calculate performance using class notes approach
lm_medium_test_metrics <- lm_medium_predictions |>
  metrics(
    truth = actual_days,
    estimate = pred
  ) |>
  mutate(
    model = "Linear Regression",
    recipe = "Medium"
  )

# 7. Display final test metrics
print(lm_medium_test_metrics)

# 8. Save combined predictions
saveRDS(
  lm_medium_predictions,
  "data/checkpoints/test_predictions_lm_medium.rds"
)

# 9. Save final test metrics
saveRDS(
  lm_medium_test_metrics,
  "data/checkpoints/test_metrics_lm_medium.rds"
)

# 10. Verify both checkpoints
cat(
  "Predictions saved:",
  file.exists(
    "data/checkpoints/test_predictions_lm_medium.rds"
  ),
  "\n"
)

cat(
  "Metrics saved:",
  file.exists(
    "data/checkpoints/test_metrics_lm_medium.rds"
  ),
  "\n"
)

# 11. Free memory
rm(lm_medium_predictions)
gc()




# ============================================================
# STEP 28C.1
# MEMORY RECOVERY AND MODEL EVALUATION VERIFICATION
# ============================================================

# 1. Verify completed test evaluation checkpoints
file.exists(
  "data/checkpoints/test_metrics_lm_easy.rds"
)

file.exists(
  "data/checkpoints/test_metrics_lm_medium.rds"
)

# 2. Load only the saved metrics
lm_easy_test_metrics <- readRDS(
  "data/checkpoints/test_metrics_lm_easy.rds"
)

lm_medium_test_metrics <- readRDS(
  "data/checkpoints/test_metrics_lm_medium.rds"
)

# 3. Display both model results
print(lm_easy_test_metrics)
print(lm_medium_test_metrics)

# 4. Verify next fitted model exists
file.exists(
  "data/checkpoints/fitted_lm_hard.rds"
)

# 5. Check memory usage
gc()


# ============================================================
# STEP 28C.1
# LINEAR REGRESSION + HARD
# LOAD FITTED MODEL AND CHECK MEMORY
# ============================================================

# 1. Verify model checkpoint
model_path <- "data/checkpoints/fitted_lm_hard.rds"

stopifnot(file.exists(model_path))

# 2. Check saved model size
cat(
  "Model file size (MB):",
  round(file.info(model_path)$size / 1024^2, 2),
  "\n"
)

# 3. Load fitted model
fitted_lm_hard <- readRDS(model_path)

# 4. Verify model loaded
cat(
  "Model loaded successfully:",
  inherits(fitted_lm_hard, "workflow"),
  "\n"
)

# 5. Check memory usage
gc()



# ============================================================
# STEP 28B.11
# SAVE AND VALIDATE LIGHTWEIGHT LM MEDIUM MODEL
# ============================================================

library(tidymodels)

# 1. Save corrected lightweight model separately
saveRDS(
  fitted_lm_medium_light,
  "data/checkpoints/fitted_lm_medium_light_validated.rds"
)

# 2. Verify saved checkpoint
file.exists(
  "data/checkpoints/fitted_lm_medium_light_validated.rds"
)

# 3. Select a small sample of test observations
set.seed(681)

test_sample <- testing(case_split) |>
  slice_sample(n = 20)

# 4. Apply training-derived unseen-category mapping
known_districts <- unique(
  as.character(training(case_split)$state_district)
)

unseen <- !is.na(test_sample$state_district) &
  !(test_sample$state_district %in% known_districts)

test_sample$state_district[unseen] <- "other"

# 5. Predict with both models
pred_original_sample <- predict(
  fitted_lm_medium,
  new_data = test_sample
)

pred_light_sample <- predict(
  fitted_lm_medium_light,
  new_data = test_sample
)

# 6. Verify prediction equivalence
cat(
  "Predictions equivalent:",
  isTRUE(all.equal(
    pred_original_sample$.pred,
    pred_light_sample$.pred,
    tolerance = 1e-10
  )),
  "\n"
)

# 7. Display maximum absolute difference
cat(
  "Maximum prediction difference:",
  max(abs(
    pred_original_sample$.pred -
      pred_light_sample$.pred
  )),
  "\n"
)

# 8. Check lightweight model size
cat(
  "Lightweight model size (MB):",
  as.numeric(
    object.size(fitted_lm_medium_light)
  ) / 1024^2,
  "\n"
)




# ============================================================
# STEP 28B.13A
# LINEAR REGRESSION + MEDIUM
# BATCH PREDICTIONS ON HELD-OUT TEST DATA
# ============================================================

library(tidymodels)

# 1. Load original split
case_split <- readRDS(
  "data/checkpoints/case_split.rds"
)

# 2. Extract training and test data
case_train <- training(case_split)
case_test <- testing(case_split)

cat("Test observations:", nrow(case_test), "\n")

# 3. Identify training district categories
known_districts <- unique(
  as.character(case_train$state_district)
)

# 4. Prepare test predictors without changing original data
case_test_medium <- case_test

unseen <- !is.na(case_test_medium$state_district) &
  !(as.character(case_test_medium$state_district) %in%
      known_districts)

cat("Unseen district observations:", sum(unseen), "\n")

case_test_medium$state_district <- as.character(
  case_test_medium$state_district
)

case_test_medium$state_district[unseen] <- "other"

# 5. Create batch indices
batch_size <- 2000

batch_ids <- split(
  seq_len(nrow(case_test_medium)),
  ceiling(seq_len(nrow(case_test_medium)) / batch_size)
)

# 6. Create prediction vector
pred_log <- numeric(nrow(case_test_medium))

# 7. Generate predictions one batch at a time
for (i in seq_along(batch_ids)) {

  idx <- batch_ids[[i]]

  batch_predictions <- predict(
    fitted_lm_medium_light,
    new_data = case_test_medium[idx, , drop = FALSE]
  )

  pred_log[idx] <- batch_predictions$.pred

  rm(batch_predictions)

  if (i %% 10 == 0) {
    cat("Completed batch", i,
        "of", length(batch_ids), "\n")
    gc(verbose = FALSE)
  }
}

# 8. Create compact prediction table
lm_medium_test_predictions <- tibble(
  actual_days = expm1(case_test$log_duration_days),
  pred = expm1(pred_log)
)

# 9. Check prediction completeness
cat(
  "Prediction rows:",
  nrow(lm_medium_test_predictions),
  "\n"
)

cat(
  "Missing predictions:",
  sum(is.na(lm_medium_test_predictions$pred)),
  "\n"
)

# 10. Save predictions
saveRDS(
  lm_medium_test_predictions,
  "data/checkpoints/test_predictions_lm_medium.rds"
)


# ============================================================
# STEP 28C.1
# LOAD LINEAR REGRESSION + EXPERIMENTAL
# MEMORY CHECK ONLY
# ============================================================

library(tidymodels)

# 1. Confirm saved model exists
file.exists(
  "data/checkpoints/fitted_lm_experimental.rds"
)

# 2. Load fitted Experimental model
fitted_lm_experimental <- readRDS(
  "data/checkpoints/fitted_lm_experimental.rds"
)

# 3. Verify fitted workflow
cat(
  "Model loaded:",
  inherits(fitted_lm_experimental, "workflow"),
  "\n"
)

# 4. Inspect memory usage
cat(
  "Model size in memory (MB):",
  round(
    as.numeric(object.size(fitted_lm_experimental)) /
      1024^2,
    2
  ),
  "\n"
)

gc()


# 11. Verify checkpoint
file.exists(
  "data/checkpoints/test_predictions_lm_medium.rds"
)



# ============================================================
# STEP 28B.13B
# LINEAR REGRESSION + MEDIUM
# FINAL HELD-OUT TEST METRICS
# ============================================================

library(tidymodels)

# 1. Load saved test predictions
lm_medium_test_predictions <- readRDS(
  "data/checkpoints/test_predictions_lm_medium.rds"
)

# 2. Calculate evaluation metrics
lm_medium_test_metrics <- lm_medium_test_predictions |>
  metrics(
    truth = actual_days,
    estimate = pred
  ) |>
  mutate(
    model = "Linear Regression",
    recipe = "Medium"
  )

# 3. Display results
print(lm_medium_test_metrics)

# 4. Save metrics checkpoint
saveRDS(
  lm_medium_test_metrics,
  "data/checkpoints/test_metrics_lm_medium.rds"
)

# 5. Verify checkpoint
file.exists(
  "data/checkpoints/test_metrics_lm_medium.rds"
)

# 6. Release memory from large fitted models
if (exists("fitted_lm_medium_light")) {
  rm(fitted_lm_medium_light)
}

if (exists("fitted_lm_medium")) {
  rm(fitted_lm_medium)
}

gc()



# ============================================================
# STEP 28D.1
# RIDGE REGRESSION + EASY
# HELD-OUT TEST EVALUATION
# ============================================================

library(tidymodels)

# 1. Load fitted Ridge Easy model
fitted_ridge_easy <- readRDS(
  "data/checkpoints/fitted_ridge_easy.rds"
)

# 2. Load original train/test split
case_split <- readRDS(
  "data/checkpoints/case_split.rds"
)

case_test <- testing(case_split)

# 3. Generate predictions
ridge_easy_predictions <- predict(
  fitted_ridge_easy,
  new_data = case_test
) |>
  bind_cols(case_test) |>
  mutate(
    actual_days = expm1(log_duration_days),
    pred = expm1(.pred)
  ) |>
  select(actual_days, pred)

# 4. Verify prediction completeness
cat(
  "Prediction rows:",
  nrow(ridge_easy_predictions),
  "\n"
)

cat(
  "Missing predictions:",
  sum(is.na(ridge_easy_predictions$pred)),
  "\n"
)

# 5. Calculate test metrics
ridge_easy_test_metrics <- ridge_easy_predictions |>
  metrics(
    truth = actual_days,
    estimate = pred
  ) |>
  mutate(
    model = "Ridge Regression",
    recipe = "Easy"
  )

# 6. Display results
print(ridge_easy_test_metrics)

# 7. Save checkpoints
saveRDS(
  ridge_easy_predictions,
  "data/checkpoints/test_predictions_ridge_easy.rds"
)

saveRDS(
  ridge_easy_test_metrics,
  "data/checkpoints/test_metrics_ridge_easy.rds"
)

# 8. Verify saved checkpoints
file.exists(
  "data/checkpoints/test_predictions_ridge_easy.rds"
)

file.exists(
  "data/checkpoints/test_metrics_ridge_easy.rds"
)

# 9. Release fitted model memory
rm(fitted_ridge_easy)
gc()





# ============================================================
# STEP 28D.2
# LASSO REGRESSION + EASY
# HELD-OUT TEST EVALUATION
# ============================================================

library(tidymodels)

# 1. Load fitted Lasso Easy model
fitted_lasso_easy <- readRDS(
  "data/checkpoints/fitted_lasso_easy.rds"
)

# 2. Load original train/test split
case_split <- readRDS(
  "data/checkpoints/case_split.rds"
)

case_test <- testing(case_split)

# 3. Generate predictions
lasso_easy_predictions <- predict(
  fitted_lasso_easy,
  new_data = case_test
) |>
  bind_cols(case_test) |>
  mutate(
    actual_days = expm1(log_duration_days),
    pred = expm1(.pred)
  ) |>
  select(actual_days, pred)

# 4. Verify prediction completeness
cat(
  "Prediction rows:",
  nrow(lasso_easy_predictions),
  "\n"
)

cat(
  "Missing predictions:",
  sum(is.na(lasso_easy_predictions$pred)),
  "\n"
)

# 5. Calculate test metrics
lasso_easy_test_metrics <- lasso_easy_predictions |>
  metrics(
    truth = actual_days,
    estimate = pred
  ) |>
  mutate(
    model = "Lasso Regression",
    recipe = "Easy"
  )

# 6. Display results
print(lasso_easy_test_metrics)

# 7. Save prediction checkpoint
saveRDS(
  lasso_easy_predictions,
  "data/checkpoints/test_predictions_lasso_easy.rds"
)

# 8. Save metrics checkpoint
saveRDS(
  lasso_easy_test_metrics,
  "data/checkpoints/test_metrics_lasso_easy.rds"
)

# 9. Verify both checkpoints
cat(
  "Predictions saved:",
  file.exists(
    "data/checkpoints/test_predictions_lasso_easy.rds"
  ),
  "\n"
)

cat(
  "Metrics saved:",
  file.exists(
    "data/checkpoints/test_metrics_lasso_easy.rds"
  ),
  "\n"
)

# 10. Release memory
rm(fitted_lasso_easy)
gc()




# ============================================================
# STEP 28D.3
# DECISION TREE + EASY
# HELD-OUT TEST EVALUATION
# ============================================================

library(tidymodels)

# 1. Load fitted Decision Tree Easy model
fitted_tree_easy <- readRDS(
  "data/checkpoints/fitted_tree_easy.rds"
)

# 2. Load original train/test split
case_split <- readRDS(
  "data/checkpoints/case_split.rds"
)

case_test <- testing(case_split)

# 3. Generate predictions
tree_easy_predictions <- predict(
  fitted_tree_easy,
  new_data = case_test
) |>
  bind_cols(case_test) |>
  mutate(
    actual_days = expm1(log_duration_days),
    pred = expm1(.pred)
  ) |>
  select(actual_days, pred)

# 4. Verify prediction completeness
cat(
  "Prediction rows:",
  nrow(tree_easy_predictions),
  "\n"
)

cat(
  "Missing predictions:",
  sum(is.na(tree_easy_predictions$pred)),
  "\n"
)

# 5. Calculate test metrics
tree_easy_test_metrics <- tree_easy_predictions |>
  metrics(
    truth = actual_days,
    estimate = pred
  ) |>
  mutate(
    model = "Decision Tree",
    recipe = "Easy"
  )

# 6. Display results
print(tree_easy_test_metrics)

# 7. Save prediction checkpoint
saveRDS(
  tree_easy_predictions,
  "data/checkpoints/test_predictions_tree_easy.rds"
)

# 8. Save metrics checkpoint
saveRDS(
  tree_easy_test_metrics,
  "data/checkpoints/test_metrics_tree_easy.rds"
)

# 9. Verify checkpoints
cat(
  "Predictions saved:",
  file.exists(
    "data/checkpoints/test_predictions_tree_easy.rds"
  ),
  "\n"
)

cat(
  "Metrics saved:",
  file.exists(
    "data/checkpoints/test_metrics_tree_easy.rds"
  ),
  "\n"
)

# 10. Release memory
rm(fitted_tree_easy)
gc()




# ============================================================
# STEP 28E.1
# RIDGE REGRESSION + MEDIUM
# HELD-OUT TEST EVALUATION
# ============================================================

library(tidymodels)

# 1. Load fitted model
fitted_ridge_medium <- readRDS(
  "data/checkpoints/fitted_ridge_medium.rds"
)

# 2. Load original train/test split
case_split <- readRDS(
  "data/checkpoints/case_split.rds"
)

case_test <- testing(case_split)

# 3. Generate predictions
ridge_medium_predictions <- predict(
  fitted_ridge_medium,
  new_data = case_test
) |>
  bind_cols(case_test) |>
  mutate(
    actual_days = expm1(log_duration_days),
    pred = expm1(.pred)
  ) |>
  select(actual_days, pred)

# 4. Verify prediction completeness
cat(
  "Prediction rows:",
  nrow(ridge_medium_predictions),
  "\n"
)

cat(
  "Missing predictions:",
  sum(is.na(ridge_medium_predictions$pred)),
  "\n"
)

# 5. Calculate test metrics
ridge_medium_test_metrics <- ridge_medium_predictions |>
  metrics(
    truth = actual_days,
    estimate = pred
  ) |>
  mutate(
    model = "Ridge Regression",
    recipe = "Medium"
  )

# 6. Display results
print(ridge_medium_test_metrics)

# 7. Save checkpoints
saveRDS(
  ridge_medium_predictions,
  "data/checkpoints/test_predictions_ridge_medium.rds"
)

saveRDS(
  ridge_medium_test_metrics,
  "data/checkpoints/test_metrics_ridge_medium.rds"
)

# 8. Verify checkpoints
cat(
  "Predictions saved:",
  file.exists(
    "data/checkpoints/test_predictions_ridge_medium.rds"
  ),
  "\n"
)

cat(
  "Metrics saved:",
  file.exists(
    "data/checkpoints/test_metrics_ridge_medium.rds"
  ),
  "\n"
)

# 9. Release memory
rm(fitted_ridge_medium)
gc()





# ============================================================
# STEP 28E.2
# LASSO REGRESSION + MEDIUM
# HELD-OUT TEST EVALUATION
# ============================================================

library(tidymodels)

# 1. Load fitted Lasso Medium model
fitted_lasso_medium <- readRDS(
  "data/checkpoints/fitted_lasso_medium.rds"
)

# 2. Load original train/test split
case_split <- readRDS(
  "data/checkpoints/case_split.rds"
)

case_test <- testing(case_split)

# 3. Generate predictions
lasso_medium_predictions <- predict(
  fitted_lasso_medium,
  new_data = case_test
) |>
  bind_cols(case_test) |>
  mutate(
    actual_days = expm1(log_duration_days),
    pred = expm1(.pred)
  ) |>
  select(actual_days, pred)

# 4. Verify prediction completeness
cat(
  "Prediction rows:",
  nrow(lasso_medium_predictions),
  "\n"
)

cat(
  "Missing predictions:",
  sum(is.na(lasso_medium_predictions$pred)),
  "\n"
)

# 5. Calculate test metrics
lasso_medium_test_metrics <- lasso_medium_predictions |>
  metrics(
    truth = actual_days,
    estimate = pred
  ) |>
  mutate(
    model = "Lasso Regression",
    recipe = "Medium"
  )

# 6. Display results
print(lasso_medium_test_metrics)

# 7. Save prediction checkpoint
saveRDS(
  lasso_medium_predictions,
  "data/checkpoints/test_predictions_lasso_medium.rds"
)

# 8. Save metrics checkpoint
saveRDS(
  lasso_medium_test_metrics,
  "data/checkpoints/test_metrics_lasso_medium.rds"
)

# 9. Verify checkpoints
cat(
  "Predictions saved:",
  file.exists(
    "data/checkpoints/test_predictions_lasso_medium.rds"
  ),
  "\n"
)

cat(
  "Metrics saved:",
  file.exists(
    "data/checkpoints/test_metrics_lasso_medium.rds"
  ),
  "\n"
)

# 10. Release memory
rm(fitted_lasso_medium)
gc()





# ============================================================
# STEP 28E.3
# DECISION TREE + MEDIUM
# HELD-OUT TEST EVALUATION
# ============================================================

library(tidymodels)

# 1. Load fitted Decision Tree + Medium model
fitted_tree_medium <- readRDS(
  "data/checkpoints/fitted_tree_medium.rds"
)

# 2. Load original train/test split
case_split <- readRDS(
  "data/checkpoints/case_split.rds"
)

case_test <- testing(case_split)

# 3. Generate predictions using class notes approach
tree_medium_predictions <- predict(
  fitted_tree_medium,
  new_data = case_test
) |>
  bind_cols(case_test) |>
  mutate(
    actual_days = expm1(log_duration_days),
    pred = expm1(.pred)
  ) |>
  select(actual_days, pred)

# 4. Verify prediction completeness
cat(
  "Prediction rows:",
  nrow(tree_medium_predictions),
  "\n"
)

cat(
  "Missing predictions:",
  sum(is.na(tree_medium_predictions$pred)),
  "\n"
)

# 5. Calculate test metrics
tree_medium_test_metrics <- tree_medium_predictions |>
  metrics(
    truth = actual_days,
    estimate = pred
  ) |>
  mutate(
    model = "Decision Tree",
    recipe = "Medium"
  )

# 6. Display results
print(tree_medium_test_metrics)

# 7. Save prediction checkpoint
saveRDS(
  tree_medium_predictions,
  "data/checkpoints/test_predictions_tree_medium.rds"
)

# 8. Save metrics checkpoint
saveRDS(
  tree_medium_test_metrics,
  "data/checkpoints/test_metrics_tree_medium.rds"
)

# 9. Verify both checkpoints
cat(
  "Predictions saved:",
  file.exists(
    "data/checkpoints/test_predictions_tree_medium.rds"
  ),
  "\n"
)

cat(
  "Metrics saved:",
  file.exists(
    "data/checkpoints/test_metrics_tree_medium.rds"
  ),
  "\n"
)

# 10. Release memory
rm(fitted_tree_medium)
gc()




# ============================================================
# STEP 28F.1
# RIDGE REGRESSION + HARD
# HELD-OUT TEST EVALUATION
# ============================================================

library(tidymodels)

# 1. Load fitted Ridge + Hard model
fitted_ridge_hard <- readRDS(
  "data/checkpoints/fitted_ridge_hard.rds"
)

# 2. Load original train/test split
case_split <- readRDS(
  "data/checkpoints/case_split.rds"
)

case_test <- testing(case_split)

# 3. Generate predictions
ridge_hard_predictions <- predict(
  fitted_ridge_hard,
  new_data = case_test
) |>
  bind_cols(case_test) |>
  mutate(
    actual_days = expm1(log_duration_days),
    pred = expm1(.pred)
  ) |>
  select(actual_days, pred)

# 4. Verify prediction completeness
cat(
  "Prediction rows:",
  nrow(ridge_hard_predictions),
  "\n"
)

cat(
  "Missing predictions:",
  sum(is.na(ridge_hard_predictions$pred)),
  "\n"
)

cat(
  "Non-finite predictions:",
  sum(!is.finite(ridge_hard_predictions$pred)),
  "\n"
)

# 5. Calculate held-out test metrics
ridge_hard_test_metrics <- ridge_hard_predictions |>
  metrics(
    truth = actual_days,
    estimate = pred
  ) |>
  mutate(
    model = "Ridge Regression",
    recipe = "Hard"
  )

# 6. Display results
print(ridge_hard_test_metrics)

# 7. Save prediction checkpoint
saveRDS(
  ridge_hard_predictions,
  "data/checkpoints/test_predictions_ridge_hard.rds"
)

# 8. Save metrics checkpoint
saveRDS(
  ridge_hard_test_metrics,
  "data/checkpoints/test_metrics_ridge_hard.rds"
)

# 9. Verify saved checkpoints
cat(
  "Predictions saved:",
  file.exists(
    "data/checkpoints/test_predictions_ridge_hard.rds"
  ),
  "\n"
)

cat(
  "Metrics saved:",
  file.exists(
    "data/checkpoints/test_metrics_ridge_hard.rds"
  ),
  "\n"
)

# 10. Release model memory
rm(fitted_ridge_hard)
gc()





# ============================================================
# STEP 28F.2
# LASSO REGRESSION + HARD
# HELD-OUT TEST EVALUATION
# ============================================================

library(tidymodels)

# 1. Load fitted Lasso + Hard model
fitted_lasso_hard <- readRDS(
  "data/checkpoints/fitted_lasso_hard.rds"
)

# 2. Load original train/test split
case_split <- readRDS(
  "data/checkpoints/case_split.rds"
)

case_test <- testing(case_split)

# 3. Generate held-out test predictions
lasso_hard_predictions <- predict(
  fitted_lasso_hard,
  new_data = case_test
) |>
  bind_cols(case_test) |>
  mutate(
    actual_days = expm1(log_duration_days),
    pred = expm1(.pred)
  ) |>
  select(actual_days, pred)

# 4. Verify prediction completeness
cat(
  "Prediction rows:",
  nrow(lasso_hard_predictions),
  "\n"
)

cat(
  "Missing predictions:",
  sum(is.na(lasso_hard_predictions$pred)),
  "\n"
)

cat(
  "Non-finite predictions:",
  sum(!is.finite(lasso_hard_predictions$pred)),
  "\n"
)

# 5. Calculate held-out test metrics
lasso_hard_test_metrics <- lasso_hard_predictions |>
  metrics(
    truth = actual_days,
    estimate = pred
  ) |>
  mutate(
    model = "Lasso Regression",
    recipe = "Hard"
  )

# 6. Display results
print(lasso_hard_test_metrics)

# 7. Save prediction checkpoint
saveRDS(
  lasso_hard_predictions,
  "data/checkpoints/test_predictions_lasso_hard.rds"
)

# 8. Save metrics checkpoint
saveRDS(
  lasso_hard_test_metrics,
  "data/checkpoints/test_metrics_lasso_hard.rds"
)

# 9. Verify saved checkpoints
cat(
  "Predictions saved:",
  file.exists(
    "data/checkpoints/test_predictions_lasso_hard.rds"
  ),
  "\n"
)

cat(
  "Metrics saved:",
  file.exists(
    "data/checkpoints/test_metrics_lasso_hard.rds"
  ),
  "\n"
)

# 10. Release memory
rm(fitted_lasso_hard)
gc()




# ============================================================
# STEP 28F.3
# DECISION TREE + HARD
# HELD-OUT TEST EVALUATION
# ============================================================

library(tidymodels)

# 1. Load fitted Decision Tree + Hard model
fitted_tree_hard <- readRDS(
  "data/checkpoints/fitted_tree_hard.rds"
)

# 2. Load original train/test split
case_split <- readRDS(
  "data/checkpoints/case_split.rds"
)

case_test <- testing(case_split)

# 3. Generate held-out test predictions
tree_hard_predictions <- predict(
  fitted_tree_hard,
  new_data = case_test
) |>
  bind_cols(case_test) |>
  mutate(
    actual_days = expm1(log_duration_days),
    pred = expm1(.pred)
  ) |>
  select(actual_days, pred)

# 4. Verify prediction completeness
cat(
  "Prediction rows:",
  nrow(tree_hard_predictions),
  "\n"
)

cat(
  "Missing predictions:",
  sum(is.na(tree_hard_predictions$pred)),
  "\n"
)

cat(
  "Non-finite predictions:",
  sum(!is.finite(tree_hard_predictions$pred)),
  "\n"
)

# 5. Calculate held-out test metrics
tree_hard_test_metrics <- tree_hard_predictions |>
  metrics(
    truth = actual_days,
    estimate = pred
  ) |>
  mutate(
    model = "Decision Tree",
    recipe = "Hard"
  )

# 6. Display results
print(tree_hard_test_metrics)

# 7. Save prediction checkpoint
saveRDS(
  tree_hard_predictions,
  "data/checkpoints/test_predictions_tree_hard.rds"
)

# 8. Save metrics checkpoint
saveRDS(
  tree_hard_test_metrics,
  "data/checkpoints/test_metrics_tree_hard.rds"
)

# 9. Verify saved checkpoints
cat(
  "Predictions saved:",
  file.exists(
    "data/checkpoints/test_predictions_tree_hard.rds"
  ),
  "\n"
)

cat(
  "Metrics saved:",
  file.exists(
    "data/checkpoints/test_metrics_tree_hard.rds"
  ),
  "\n"
)

# 10. Release memory
rm(fitted_tree_hard)
gc()






# ============================================================
# STEP 28G.1
# RIDGE REGRESSION + EXPERIMENTAL
# HELD-OUT TEST EVALUATION
# ============================================================

library(tidymodels)

# 1. Load fitted Ridge + Experimental model
fitted_ridge_experimental <- readRDS(
  "data/checkpoints/fitted_ridge_experimental.rds"
)

# 2. Load original train/test split
case_split <- readRDS(
  "data/checkpoints/case_split.rds"
)

case_test <- testing(case_split)

# 3. Generate held-out test predictions
ridge_experimental_predictions <- predict(
  fitted_ridge_experimental,
  new_data = case_test
) |>
  bind_cols(case_test) |>
  mutate(
    actual_days = expm1(log_duration_days),
    pred = expm1(.pred)
  ) |>
  select(actual_days, pred)

# 4. Verify prediction completeness
cat(
  "Prediction rows:",
  nrow(ridge_experimental_predictions),
  "\n"
)

cat(
  "Missing predictions:",
  sum(is.na(ridge_experimental_predictions$pred)),
  "\n"
)

cat(
  "Non-finite predictions:",
  sum(!is.finite(ridge_experimental_predictions$pred)),
  "\n"
)

# 5. Calculate held-out test metrics
ridge_experimental_test_metrics <-
  ridge_experimental_predictions |>
  metrics(
    truth = actual_days,
    estimate = pred
  ) |>
  mutate(
    model = "Ridge Regression",
    recipe = "Experimental"
  )

# 6. Display results
print(ridge_experimental_test_metrics)

# 7. Save prediction checkpoint
saveRDS(
  ridge_experimental_predictions,
  "data/checkpoints/test_predictions_ridge_experimental.rds"
)

# 8. Save metrics checkpoint
saveRDS(
  ridge_experimental_test_metrics,
  "data/checkpoints/test_metrics_ridge_experimental.rds"
)

# 9. Verify saved checkpoints
cat(
  "Predictions saved:",
  file.exists(
    "data/checkpoints/test_predictions_ridge_experimental.rds"
  ),
  "\n"
)

cat(
  "Metrics saved:",
  file.exists(
    "data/checkpoints/test_metrics_ridge_experimental.rds"
  ),
  "\n"
)

# 10. Release model memory
rm(fitted_ridge_experimental)
gc()





# ============================================================
# STEP 28G.2
# LASSO REGRESSION + EXPERIMENTAL
# HELD-OUT TEST EVALUATION
# ============================================================

library(tidymodels)

# 1. Load fitted Lasso + Experimental model
fitted_lasso_experimental <- readRDS(
  "data/checkpoints/fitted_lasso_experimental.rds"
)

# 2. Load original train/test split
case_split <- readRDS(
  "data/checkpoints/case_split.rds"
)

case_test <- testing(case_split)

# 3. Generate held-out test predictions
lasso_experimental_predictions <- predict(
  fitted_lasso_experimental,
  new_data = case_test
) |>
  bind_cols(case_test) |>
  mutate(
    actual_days = expm1(log_duration_days),
    pred = expm1(.pred)
  ) |>
  select(actual_days, pred)

# 4. Verify prediction completeness
cat(
  "Prediction rows:",
  nrow(lasso_experimental_predictions),
  "\n"
)

cat(
  "Missing predictions:",
  sum(is.na(lasso_experimental_predictions$pred)),
  "\n"
)

cat(
  "Non-finite predictions:",
  sum(!is.finite(lasso_experimental_predictions$pred)),
  "\n"
)

# 5. Calculate held-out test metrics
lasso_experimental_test_metrics <-
  lasso_experimental_predictions |>
  metrics(
    truth = actual_days,
    estimate = pred
  ) |>
  mutate(
    model = "Lasso Regression",
    recipe = "Experimental"
  )

# 6. Display results
print(lasso_experimental_test_metrics)

# 7. Save prediction checkpoint
saveRDS(
  lasso_experimental_predictions,
  "data/checkpoints/test_predictions_lasso_experimental.rds"
)

# 8. Save metrics checkpoint
saveRDS(
  lasso_experimental_test_metrics,
  "data/checkpoints/test_metrics_lasso_experimental.rds"
)

# 9. Verify saved checkpoints
cat(
  "Predictions saved:",
  file.exists(
    "data/checkpoints/test_predictions_lasso_experimental.rds"
  ),
  "\n"
)

cat(
  "Metrics saved:",
  file.exists(
    "data/checkpoints/test_metrics_lasso_experimental.rds"
  ),
  "\n"
)

# 10. Release model memory
rm(fitted_lasso_experimental)
gc()





# ============================================================
# STEP 28G.3
# DECISION TREE + EXPERIMENTAL
# HELD-OUT TEST EVALUATION
# ============================================================

library(tidymodels)

# 1. Load fitted Decision Tree + Experimental model
fitted_tree_experimental <- readRDS(
  "data/checkpoints/fitted_tree_experimental.rds"
)

# 2. Load original train/test split
case_split <- readRDS(
  "data/checkpoints/case_split.rds"
)

case_test <- testing(case_split)

# 3. Generate held-out test predictions
tree_experimental_predictions <- predict(
  fitted_tree_experimental,
  new_data = case_test
) |>
  bind_cols(case_test) |>
  mutate(
    actual_days = expm1(log_duration_days),
    pred = expm1(.pred)
  ) |>
  select(actual_days, pred)

# 4. Verify prediction completeness
cat(
  "Prediction rows:",
  nrow(tree_experimental_predictions),
  "\n"
)

cat(
  "Missing predictions:",
  sum(is.na(tree_experimental_predictions$pred)),
  "\n"
)

cat(
  "Non-finite predictions:",
  sum(!is.finite(tree_experimental_predictions$pred)),
  "\n"
)

# 5. Calculate held-out test metrics
tree_experimental_test_metrics <-
  tree_experimental_predictions |>
  metrics(
    truth = actual_days,
    estimate = pred
  ) |>
  mutate(
    model = "Decision Tree",
    recipe = "Experimental"
  )

# 6. Display results
print(tree_experimental_test_metrics)

# 7. Save prediction checkpoint
saveRDS(
  tree_experimental_predictions,
  "data/checkpoints/test_predictions_tree_experimental.rds"
)

# 8. Save metrics checkpoint
saveRDS(
  tree_experimental_test_metrics,
  "data/checkpoints/test_metrics_tree_experimental.rds"
)

# 9. Verify saved checkpoints
cat(
  "Predictions saved:",
  file.exists(
    "data/checkpoints/test_predictions_tree_experimental.rds"
  ),
  "\n"
)

cat(
  "Metrics saved:",
  file.exists(
    "data/checkpoints/test_metrics_tree_experimental.rds"
  ),
  "\n"
)

# 10. Release memory
rm(fitted_tree_experimental)
gc()




# ============================================================
# STEP 28H.9
# REBUILD LM + EXPERIMENTAL WORKFLOW
# ============================================================

library(tidymodels)

# 1. Extract original Linear Regression model specification
lm_experimental_spec <- workflows::extract_spec_parsnip(
  workflow_lm_experimental
)

# 2. Create workflow with corrected Experimental recipe
workflow_lm_experimental_fixed <- workflow() |>
  add_recipe(recipe_experimental_fixed) |>
  add_model(lm_experimental_spec)

# 3. Display corrected workflow
print(workflow_lm_experimental_fixed)

# 4. Verify corrected recipe
check_recipe <- workflows::extract_recipe(
  workflow_lm_experimental_fixed,
  estimated = FALSE
)

check_steps <- vapply(
  check_recipe$steps,
  function(x) class(x)[1],
  character(1)
)

cat(
  "Contains step_novel:",
  "step_novel" %in% check_steps,
  "\n"
)

# 5. Save corrected workflow checkpoint
saveRDS(
  workflow_lm_experimental_fixed,
  "data/checkpoints/workflow_lm_experimental_fixed.rds"
)

# 6. Verify checkpoint
cat(
  "Workflow saved:",
  file.exists(
    "data/checkpoints/workflow_lm_experimental_fixed.rds"
  ),
  "\n"
)




# ============================================================
# STEP 28H.10
# VERIFY LM + EXPERIMENTAL TRAINING SAMPLE
# ============================================================

library(dplyr)

# 1. Load original Experimental training sample
case_train_experimental <- readRDS(
  "data/checkpoints/case_train_experimental_100k.rds"
)

# 2. Check dataset dimensions
cat(
  "Training rows:",
  nrow(case_train_experimental),
  "\n"
)

cat(
  "Training columns:",
  ncol(case_train_experimental),
  "\n"
)

# 3. Verify target variable
cat(
  "Target exists:",
  "log_duration_days" %in% names(case_train_experimental),
  "\n"
)

# 4. Check missing and non-finite target values
cat(
  "Missing target values:",
  sum(is.na(case_train_experimental$log_duration_days)),
  "\n"
)

cat(
  "Non-finite target values:",
  sum(!is.finite(case_train_experimental$log_duration_days)),
  "\n"
)

# 5. Verify corrected workflow checkpoint
cat(
  "Corrected workflow exists:",
  file.exists(
    "data/checkpoints/workflow_lm_experimental_fixed.rds"
  ),
  "\n"
)




# ============================================================
# STEP 28H.11
# REFIT LINEAR REGRESSION + EXPERIMENTAL
# ============================================================

library(tidymodels)

# 1. Load corrected workflow
workflow_lm_experimental_fixed <- readRDS(
  "data/checkpoints/workflow_lm_experimental_fixed.rds"
)

# 2. Load original training sample
case_train_experimental <- readRDS(
  "data/checkpoints/case_train_experimental_100k.rds"
)

# 3. Fit Linear Regression + Experimental
start_time <- Sys.time()

fitted_lm_experimental_fixed <- fit(
  workflow_lm_experimental_fixed,
  data = case_train_experimental
)

end_time <- Sys.time()

cat(
  "Model fitting time (minutes):",
  round(
    as.numeric(
      difftime(end_time, start_time, units = "mins")
    ),
    2
  ),
  "\n"
)

cat("Model fitted successfully: TRUE\n")

# 4. Check fitted model class
print(class(fitted_lm_experimental_fixed))

# 5. Check fitted model size in memory
cat(
  "Fitted model size (MB):",
  round(
    as.numeric(
      object.size(fitted_lm_experimental_fixed)
    ) / 1024^2,
    2
  ),
  "\n"
)




# ============================================================
# STEP 28H.15
# LM + EXPERIMENTAL - HELD-OUT TEST EVALUATION
# ============================================================

library(tidymodels)

# 1. Load validated fitted model
fitted_lm_experimental <- readRDS(
  "data/checkpoints/fitted_lm_experimental_light_validated.rds"
)

# 2. Load original held-out test data
case_split <- readRDS(
  "data/checkpoints/case_split.rds"
)

case_test <- testing(case_split)

# 3. Set batch size
batch_size <- 2000
n_test <- nrow(case_test)

cat("Total test observations:", n_test, "\n")

# 4. Create prediction storage
predicted_log <- numeric(n_test)

# 5. Generate predictions in batches
for (start_row in seq(1, n_test, by = batch_size)) {

  end_row <- min(start_row + batch_size - 1, n_test)

  batch_data <- case_test[start_row:end_row, ]

  batch_predictions <- predict(
    fitted_lm_experimental,
    new_data = batch_data
  )

  predicted_log[start_row:end_row] <- batch_predictions$.pred

  if (start_row == 1 || end_row %% 20000 == 0 ||
      end_row == n_test) {

    cat(
      "Processed:",
      end_row,
      "of",
      n_test,
      "\n"
    )
  }
}

# 6. Convert predictions back to days
lm_experimental_predictions <- tibble(
  actual_days = expm1(case_test$log_duration_days),
  pred = expm1(predicted_log)
)

# 7. Verify prediction completeness
cat(
  "Prediction rows:",
  nrow(lm_experimental_predictions),
  "\n"
)

cat(
  "Missing predictions:",
  sum(is.na(lm_experimental_predictions$pred)),
  "\n"
)

cat(
  "Non-finite predictions:",
  sum(!is.finite(lm_experimental_predictions$pred)),
  "\n"
)

# 8. Stop if predictions are incomplete
stopifnot(
  nrow(lm_experimental_predictions) == 179997,
  all(is.finite(lm_experimental_predictions$pred))
)

# 9. Calculate held-out test metrics
lm_experimental_test_metrics <- lm_experimental_predictions |>
  metrics(
    truth = actual_days,
    estimate = pred
  ) |>
  mutate(
    model = "Linear Regression",
    recipe = "Experimental"
  )

# 10. Display results
print(lm_experimental_test_metrics)

# 11. Save prediction checkpoint
saveRDS(
  lm_experimental_predictions,
  "data/checkpoints/test_predictions_lm_experimental.rds"
)

# 12. Save metrics checkpoint
saveRDS(
  lm_experimental_test_metrics,
  "data/checkpoints/test_metrics_lm_experimental.rds"
)

# 13. Verify saved checkpoints
cat(
  "Predictions saved:",
  file.exists(
    "data/checkpoints/test_predictions_lm_experimental.rds"
  ),
  "\n"
)

cat(
  "Metrics saved:",
  file.exists(
    "data/checkpoints/test_metrics_lm_experimental.rds"
  ),
  "\n"
)

# 14. Release memory
rm(
  fitted_lm_experimental,
  batch_data,
  batch_predictions,
  predicted_log
)

gc()




# ============================================================
# STEP 28I.7
# REBUILD LM + HARD WORKFLOW
# USING THE EXPERIMENTAL 100K TRAINING SAMPLE
# ============================================================

library(tidymodels)

# 1. Load original saved workflows
all_workflows <- readRDS(
  "data/checkpoints/all_workflows.rds"
)

# 2. Extract original LM + Hard model specification
lm_hard_spec <- workflows::extract_spec_parsnip(
  all_workflows[["lm_hard"]]
)

# 3. Load corrected Hard recipe
recipe_hard_fixed <- readRDS(
  "data/checkpoints/recipe_hard_fixed.rds"
)

# 4. Verify unseen-category handling
hard_step_types <- vapply(
  recipe_hard_fixed$steps,
  function(x) class(x)[1],
  character(1)
)

cat(
  "Contains step_novel:",
  "step_novel" %in% hard_step_types,
  "\n"
)

# 5. Create corrected LM + Hard workflow
workflow_lm_hard_fixed <- workflow() |>
  add_recipe(recipe_hard_fixed) |>
  add_model(lm_hard_spec)

# 6. Display workflow
print(workflow_lm_hard_fixed)

# 7. Save corrected workflow
saveRDS(
  workflow_lm_hard_fixed,
  "data/checkpoints/workflow_lm_hard_fixed.rds"
)

# 8. Verify saved checkpoint
cat(
  "Workflow saved:",
  file.exists(
    "data/checkpoints/workflow_lm_hard_fixed.rds"
  ),
  "\n"
)

# 9. Release unnecessary objects
rm(all_workflows)
gc()



# ============================================================
# STEP 28I.9
# FIT LINEAR REGRESSION + HARD
# USING THE 100K TRAINING SAMPLE
# ============================================================

library(tidymodels)

# 1. Load corrected workflow
workflow_lm_hard_fixed <- readRDS(
  "data/checkpoints/workflow_lm_hard_fixed.rds"
)

# 2. Load the same training sample used for Experimental
case_train_100k <- readRDS(
  "data/checkpoints/case_train_experimental_100k.rds"
)

# 3. Fit Linear Regression + Hard
start_time <- Sys.time()

fitted_lm_hard_fixed <- fit(
  workflow_lm_hard_fixed,
  data = case_train_100k
)

end_time <- Sys.time()

# 4. Display fitting time
cat(
  "Model fitting time (minutes):",
  round(
    as.numeric(
      difftime(
        end_time,
        start_time,
        units = "mins"
      )
    ),
    2
  ),
  "\n"
)

# 5. Verify fitted workflow
cat(
  "Model fitted successfully:",
  inherits(fitted_lm_hard_fixed, "workflow"),
  "\n"
)

# 6. Check fitted model size
cat(
  "Fitted model size (MB):",
  round(
    as.numeric(
      object.size(fitted_lm_hard_fixed)
    ) / 1024^2,
    2
  ),
  "\n"
)

# 7. Inspect regression engine components
lm_hard_engine <- workflows::extract_fit_engine(
  fitted_lm_hard_fixed
)

cat(
  "Stored model data size (MB):",
  round(
    as.numeric(object.size(lm_hard_engine$model)) / 1024^2,
    2
  ),
  "\n"
)

cat(
  "QR decomposition size (MB):",
  round(
    as.numeric(object.size(lm_hard_engine$qr)) / 1024^2,
    2
  ),
  "\n"
)

# 8. Release temporary engine reference
rm(lm_hard_engine)
gc()





# ============================================================
# STEP 28I.10
# CREATE AND VALIDATE LIGHTER LM + HARD MODEL
# ============================================================

library(tidymodels)

# 1. Load held-out test split
case_split <- readRDS(
  "data/checkpoints/case_split.rds"
)

case_test <- testing(case_split)

# 2. Select 20 observations for validation
test_sample <- case_test[1:20, ]

# 3. Generate predictions from original fitted model
original_predictions <- predict(
  fitted_lm_hard_fixed,
  new_data = test_sample
)

# 4. Create lighter copy
fitted_lm_hard_light <- fitted_lm_hard_fixed

# 5. Remove stored model data only
fitted_lm_hard_light$fit$fit$fit$model <- NULL

# IMPORTANT: Preserve the QR decomposition.

# 6. Generate predictions from lighter model
light_predictions <- predict(
  fitted_lm_hard_light,
  new_data = test_sample
)

# 7. Compare predictions
predictions_identical <- isTRUE(
  all.equal(
    original_predictions$.pred,
    light_predictions$.pred,
    tolerance = 1e-10
  )
)

cat(
  "Predictions identical:",
  predictions_identical,
  "\n"
)

# 8. Check lighter model size
cat(
  "Lighter model size (MB):",
  round(
    as.numeric(
      object.size(fitted_lm_hard_light)
    ) / 1024^2,
    2
  ),
  "\n"
)

# 9. Confirm QR decomposition is retained
cat(
  "QR retained:",
  !is.null(
    fitted_lm_hard_light$fit$fit$fit$qr
  ),
  "\n"
)

# 10. Release temporary prediction objects
rm(
  original_predictions,
  light_predictions,
  test_sample
)

gc()



# ============================================================
# STEP 28I.12
# LINEAR REGRESSION + HARD
# HELD-OUT TEST EVALUATION
# ============================================================

library(tidymodels)

# 1. Load validated fitted model
fitted_lm_hard <- readRDS(
  "data/checkpoints/fitted_lm_hard_light_validated.rds"
)

# 2. Load original held-out test split
case_split <- readRDS(
  "data/checkpoints/case_split.rds"
)

case_test <- testing(case_split)

# 3. Set batch size
batch_size <- 2000
n_test <- nrow(case_test)

cat("Total test observations:", n_test, "\n")

# 4. Create prediction storage
predicted_log <- numeric(n_test)

# 5. Generate predictions in batches
for (start_row in seq(1, n_test, by = batch_size)) {

  end_row <- min(start_row + batch_size - 1, n_test)

  batch_data <- case_test[start_row:end_row, ]

  batch_predictions <- predict(
    fitted_lm_hard,
    new_data = batch_data
  )

  predicted_log[start_row:end_row] <-
    batch_predictions$.pred

  if (
    start_row == 1 ||
    end_row %% 20000 == 0 ||
    end_row == n_test
  ) {
    cat(
      "Processed:",
      end_row,
      "of",
      n_test,
      "\n"
    )
  }
}

# 6. Convert predictions back to days
lm_hard_predictions <- tibble(
  actual_days = expm1(case_test$log_duration_days),
  pred = expm1(predicted_log)
)

# 7. Verify prediction completeness
cat(
  "Prediction rows:",
  nrow(lm_hard_predictions),
  "\n"
)

cat(
  "Missing predictions:",
  sum(is.na(lm_hard_predictions$pred)),
  "\n"
)

cat(
  "Non-finite predictions:",
  sum(!is.finite(lm_hard_predictions$pred)),
  "\n"
)

# 8. Stop if predictions are incomplete
stopifnot(
  nrow(lm_hard_predictions) == 179997,
  all(is.finite(lm_hard_predictions$pred))
)

# 9. Calculate held-out test metrics
lm_hard_test_metrics <- lm_hard_predictions |>
  metrics(
    truth = actual_days,
    estimate = pred
  ) |>
  mutate(
    model = "Linear Regression",
    recipe = "Hard"
  )

# 10. Display results
print(lm_hard_test_metrics)

# 11. Save prediction checkpoint
saveRDS(
  lm_hard_predictions,
  "data/checkpoints/test_predictions_lm_hard.rds"
)

# 12. Save metrics checkpoint
saveRDS(
  lm_hard_test_metrics,
  "data/checkpoints/test_metrics_lm_hard.rds"
)

# 13. Verify saved checkpoints
cat(
  "Predictions saved:",
  file.exists(
    "data/checkpoints/test_predictions_lm_hard.rds"
  ),
  "\n"
)

cat(
  "Metrics saved:",
  file.exists(
    "data/checkpoints/test_metrics_lm_hard.rds"
  ),
  "\n"
)

# 14. Release memory
rm(
  fitted_lm_hard,
  batch_data,
  batch_predictions,
  predicted_log
)

gc()




# ============================================================
# STEP 28J.2
# COMBINE ALL 16 MODEL EVALUATION RESULTS
# ============================================================

library(tidyverse)

# 1. Load all 16 metrics checkpoints
all_test_metrics <- purrr::map_dfr(
  model_grid$metrics_path,
  readRDS
)

# 2. Verify expected metrics
print(
  all_test_metrics |>
    count(.metric)
)

# 3. Create comparison table
model_comparison <- all_test_metrics |>
  select(model, recipe, .metric, .estimate) |>
  pivot_wider(
    names_from = .metric,
    values_from = .estimate
  ) |>
  mutate(
    across(
      c(mae, rmse, rsq),
      ~ round(.x, 4)
    )
  ) |>
  arrange(mae)

# 4. Display all 16 models
print(
  model_comparison,
  n = 16,
  width = Inf
)

# 5. Verify completeness
cat(
  "\nTotal model combinations:",
  nrow(model_comparison),
  "\n"
)

stopifnot(
  nrow(model_comparison) == 16,
  all(is.finite(model_comparison$mae)),
  all(is.finite(model_comparison$rmse)),
  all(is.finite(model_comparison$rsq))
)

# 6. Save comparison checkpoint
saveRDS(
  model_comparison,
  "data/checkpoints/model_comparison_16.rds"
)

cat(
  "Comparison saved:",
  file.exists(
    "data/checkpoints/model_comparison_16.rds"
  ),
  "\n"
)




# ============================================================
# STEP 28J.3
# CALCULATE TRADITIONAL PREDICTIVE R-SQUARED
# FOR ALL 16 MODELS
# ============================================================

library(tidymodels)

# 1. Calculate traditional R-squared from saved predictions
traditional_r2 <- purrr::map2_dfr(
  model_grid$predictions_path,
  seq_len(nrow(model_grid)),
  function(path, i) {

    predictions <- readRDS(path)

    stopifnot(
      all(c("actual_days", "pred") %in% names(predictions)),
      nrow(predictions) == 179997,
      all(is.finite(predictions$actual_days)),
      all(is.finite(predictions$pred))
    )

    r2_value <- yardstick::rsq_trad_vec(
      truth = predictions$actual_days,
      estimate = predictions$pred
    )

    tibble(
      model_code = model_grid$model[i],
      recipe_code = model_grid$recipe[i],
      r2_traditional = r2_value
    )
  }
)

# 2. Match readable model names
traditional_r2 <- traditional_r2 |>
  mutate(
    model = recode(
      model_code,
      lm = "Linear Regression",
      ridge = "Ridge Regression",
      lasso = "Lasso Regression",
      tree = "Decision Tree"
    ),
    recipe = str_to_title(recipe_code)
  ) |>
  select(model, recipe, r2_traditional)

# 3. Add traditional R-squared to comparison table
model_comparison_final <- model_comparison |>
  left_join(
    traditional_r2,
    by = c("model", "recipe")
  ) |>
  relocate(r2_traditional, .after = rsq) |>
  arrange(mae)

# 4. Verify results
stopifnot(
  nrow(model_comparison_final) == 16,
  all(is.finite(model_comparison_final$r2_traditional))
)

# 5. Display comparison
print(
  model_comparison_final,
  n = 16,
  width = Inf
)

# 6. Save updated comparison
saveRDS(
  model_comparison_final,
  "data/checkpoints/model_comparison_16_final.rds"
)

cat(
  "\nFinal comparison saved:",
  file.exists(
    "data/checkpoints/model_comparison_16_final.rds"
  ),
  "\n"
)


# ============================================================
# STEP 28J.4
# BEST MODEL — PREDICTION ERROR DIAGNOSTICS
# ============================================================

library(tidyverse)

# 1. Load best model's saved predictions
best_predictions <- readRDS(
  "data/checkpoints/test_predictions_tree_experimental.rds"
)

# 2. Calculate prediction errors
best_predictions <- best_predictions |>
  mutate(
    residual_days = actual_days - pred,
    absolute_error = abs(residual_days),
    squared_error = residual_days^2
  )

# 3. Verify observations
cat(
  "Total test observations:",
  nrow(best_predictions),
  "\n"
)

# 4. Summarize prediction performance
error_summary <- best_predictions |>
  summarise(
    mean_actual_days = mean(actual_days),
    median_actual_days = median(actual_days),
    mean_predicted_days = mean(pred),
    median_predicted_days = median(pred),
    mean_error = mean(residual_days),
    median_error = median(residual_days),
    mae = mean(absolute_error),
    median_absolute_error = median(absolute_error),
    rmse = sqrt(mean(squared_error)),
    pct_within_180_days = mean(absolute_error <= 180) * 100,
    pct_within_365_days = mean(absolute_error <= 365) * 100
  )

# 5. Display diagnostic summary
print(
  error_summary,
  width = Inf
)

# 6. Save diagnostic summary
saveRDS(
  error_summary,
  "data/checkpoints/best_model_error_summary.rds"
)

cat(
  "\nDiagnostic summary saved:",
  file.exists(
    "data/checkpoints/best_model_error_summary.rds"
  ),
  "\n"
)




# ============================================================
# STEP 28J.5
# ERROR ANALYSIS BY ACTUAL CASE DURATION
# ============================================================

library(tidyverse)

# 1. Categorize cases by actual duration
best_predictions_by_duration <- best_predictions |>
  mutate(
    duration_group = case_when(
      actual_days <= 30 ~ "0–30 days",
      actual_days <= 180 ~ "31–180 days",
      actual_days <= 365 ~ "181–365 days",
      actual_days <= 730 ~ "366–730 days",
      TRUE ~ "More than 730 days"
    ),
    duration_group = factor(
      duration_group,
      levels = c(
        "0–30 days",
        "31–180 days",
        "181–365 days",
        "366–730 days",
        "More than 730 days"
      )
    )
  )

# 2. Calculate error metrics for each group
duration_error_summary <- best_predictions_by_duration |>
  group_by(duration_group) |>
  summarise(
    n = n(),
    mean_actual_days = mean(actual_days),
    mean_predicted_days = mean(pred),
    mean_error = mean(residual_days),
    mae = mean(absolute_error),
    median_absolute_error = median(absolute_error),
    pct_within_180_days = mean(absolute_error <= 180) * 100,
    .groups = "drop"
  )

# 3. Display results
print(
  duration_error_summary,
  n = Inf,
  width = Inf
)

# 4. Save results
saveRDS(
  duration_error_summary,
  "data/checkpoints/best_model_duration_error_summary.rds"
)

cat(
  "\nDuration error summary saved:",
  file.exists(
    "data/checkpoints/best_model_duration_error_summary.rds"
  ),
  "\n"
)






# ============================================================
# STEP 28J.6
# BEST MODEL — DIAGNOSTIC VISUALIZATIONS
# ============================================================

library(tidyverse)

dir.create(
  "outputs/figures",
  recursive = TRUE,
  showWarnings = FALSE
)

# 1. Use a reproducible sample for plotting
set.seed(681)

plot_data <- best_predictions |>
  slice_sample(n = 10000)

# 2. Actual versus predicted durations
plot_actual_predicted <- ggplot(
  plot_data,
  aes(x = actual_days, y = pred)
) +
  geom_point(
    alpha = 0.18,
    size = 0.8,
    color = "#2563EB"
  ) +
  geom_abline(
    slope = 1,
    intercept = 0,
    linetype = "dashed",
    color = "#DC2626"
  ) +
  coord_cartesian(
    xlim = c(0, 2500),
    ylim = c(0, 2500)
  ) +
  labs(
    title = "Predictions increasingly underestimate long-running cases",
    subtitle = "Experimental Decision Tree | 10,000 held-out observations",
    x = "Actual case duration (days)",
    y = "Predicted case duration (days)",
    caption = "Dashed line indicates perfect prediction."
  ) +
  theme_minimal(base_size = 12)

print(plot_actual_predicted)

ggsave(
  "outputs/figures/best_model_actual_vs_predicted.png",
  plot_actual_predicted,
  width = 9,
  height = 6,
  dpi = 300
)

# 3. Residuals versus actual duration
plot_residuals <- ggplot(
  plot_data,
  aes(x = actual_days, y = residual_days)
) +
  geom_point(
    alpha = 0.18,
    size = 0.8,
    color = "#2563EB"
  ) +
  geom_hline(
    yintercept = 0,
    linetype = "dashed",
    color = "#DC2626"
  ) +
  coord_cartesian(
    xlim = c(0, 2500),
    ylim = c(-1000, 2500)
  ) +
  labs(
    title = "Prediction errors increase with actual case duration",
    subtitle = "Experimental Decision Tree | 10,000 held-out observations",
    x = "Actual case duration (days)",
    y = "Residual: actual minus predicted (days)",
    caption = "Positive residuals indicate underprediction."
  ) +
  theme_minimal(base_size = 12)

print(plot_residuals)

ggsave(
  "outputs/figures/best_model_residuals.png",
  plot_residuals,
  width = 9,
  height = 6,
  dpi = 300
)

# 4. Verify saved figures
cat(
  "Actual vs predicted figure saved:",
  file.exists(
    "outputs/figures/best_model_actual_vs_predicted.png"
  ),
  "\n"
)

cat(
  "Residual figure saved:",
  file.exists(
    "outputs/figures/best_model_residuals.png"
  ),
  "\n"
)





# ============================================================
# STEP 28J.7
# INSPECT BEST MODEL — EXPERIMENTAL DECISION TREE
# ============================================================

library(tidymodels)

# 1. Load fitted Experimental Decision Tree
fitted_tree_experimental <- readRDS(
  "data/checkpoints/fitted_tree_experimental.rds"
)

# 2. Extract underlying decision tree
tree_engine <- workflows::extract_fit_engine(
  fitted_tree_experimental
)

# 3. Display tree structure
print(tree_engine)

# 4. Display complexity parameter table
print(tree_engine$cptable)

# 5. Count terminal nodes
cat(
  "\nNumber of terminal nodes:",
  sum(tree_engine$frame$var == "<leaf>"),
  "\n"
)

# 6. Display predictors used for splitting
cat("\nVariables used in tree splits:\n")

print(
  sort(
    unique(
      tree_engine$frame$var[
        tree_engine$frame$var != "<leaf>"
      ]
    )
  )
)




# ============================================================
# STEP 28J.8
# VISUALIZE BEST MODEL — EXPERIMENTAL DECISION TREE
# ============================================================

# 1. Install visualization package if necessary
if (!requireNamespace("rpart.plot", quietly = TRUE)) {
  install.packages("rpart.plot")
}

library(rpart.plot)

# 2. Verify tree engine is available
stopifnot(
  exists("tree_engine"),
  inherits(tree_engine, "rpart")
)

# 3. Plot the fitted decision tree
rpart.plot(
  tree_engine,
  type = 2,
  extra = 101,
  fallen.leaves = TRUE,
  cex = 0.65,
  main = "Experimental Decision Tree — Court Case Duration"
)



# ============================================================
# STEP 28J.8A
# SIMPLIFIED DECISION TREE VISUALIZATION
# ============================================================

library(rpart)
library(rpart.plot)

# Keep the original fitted tree unchanged
# Create a visualization-only version

# Identify a CP value that produces approximately 3 splits
cp_3 <- tree_engine$cptable[
  which.min(abs(tree_engine$cptable[, "nsplit"] - 3)),
  "CP"
]

# Create simplified copy
tree_simple <- prune(
  tree_engine,
  cp = cp_3
)

# Check number of splits and terminal nodes
cat("Splits:", sum(tree_simple$frame$var != "<leaf>"), "\n")
cat("Terminal nodes:", sum(tree_simple$frame$var == "<leaf>"), "\n")

# Plot simplified tree
rpart.plot(
  tree_simple,
  type = 2,
  extra = 101,
  fallen.leaves = TRUE,
  cex = 0.85,
  box.palette = "Blues",
  main = "Key Splits in the Experimental Decision Tree"
)




# ============================================================
# STEP 28J.9
# VARIABLE IMPORTANCE — FULL EXPERIMENTAL DECISION TREE
# ============================================================

library(tidyverse)

# Extract variable importance from the original fitted tree
importance_table <- tibble(
  predictor = names(tree_engine$variable.importance),
  importance = as.numeric(tree_engine$variable.importance)
) |>
  mutate(
    importance_pct = 100 * importance / sum(importance)
  ) |>
  arrange(desc(importance))

# Display the 15 highest-ranked predictors
print(
  importance_table |> slice_head(n = 15),
  n = 15
)

# Plot top 15 predictors
importance_plot <- importance_table |>
  slice_head(n = 15) |>
  ggplot(
    aes(
      x = reorder(predictor, importance_pct),
      y = importance_pct
    )
  ) +
  geom_col(fill = "#2563EB") +
  coord_flip() +
  labs(
    title = "Most Influential Predictors in the Experimental Decision Tree",
    subtitle = "Variable importance from the complete fitted tree",
    x = NULL,
    y = "Share of total variable importance (%)"
  ) +
  theme_minimal(base_size = 12)

print(importance_plot)




# ============================================================
# STEP 28J.9
# VARIABLE IMPORTANCE — FULL EXPERIMENTAL DECISION TREE
# ============================================================

library(tidyverse)

# Extract variable importance from the original fitted tree
importance_table <- tibble(
  predictor = names(tree_engine$variable.importance),
  importance = as.numeric(tree_engine$variable.importance)
) |>
  mutate(
    importance_pct = 100 * importance / sum(importance)
  ) |>
  arrange(desc(importance))

# Display the 15 highest-ranked predictors
print(
  importance_table |> slice_head(n = 15),
  n = 15
)

# Plot top 15 predictors
importance_plot <- importance_table |>
  slice_head(n = 15) |>
  ggplot(
    aes(
      x = reorder(predictor, importance_pct),
      y = importance_pct
    )
  ) +
  geom_col(fill = "#2563EB") +
  coord_flip() +
  labs(
    title = "Most Influential Predictors in the Experimental Decision Tree",
    subtitle = "Variable importance from the complete fitted tree",
    x = NULL,
    y = "Share of total variable importance (%)"
  ) +
  theme_minimal(base_size = 12)

print(importance_plot)




# ============================================================
# STEP 28J.10
# GROUP VARIABLE IMPORTANCE BY ORIGINAL PREDICTOR
# ============================================================

library(tidyverse)

# Original predictors used in the Experimental recipe
original_predictors <- c(
  "number_sections_ipc",
  "case_type_group",
  "state_district",
  "filing_weekday",
  "gender_petitioner",
  "gender_defendant",
  "gender_adv_pet",
  "gender_adv_def",
  "act_name_clean",
  "section_format",
  "judge_position",
  "filing_month",
  "bailable_ipc",
  "court_name",
  "type_name_s",
  "criminal",
  "year"
)

# Match dummy columns to their original variables
grouped_importance <- importance_table |>
  mutate(
    original_predictor = vapply(
      predictor,
      function(x) {
        matches <- original_predictors[
          x == original_predictors |
            startsWith(x, paste0(original_predictors, "_"))
        ]

        if (length(matches) == 0) {
          return("Other")
        }

        matches[which.max(nchar(matches))]
      },
      character(1)
    )
  ) |>
  group_by(original_predictor) |>
  summarise(
    importance_pct = sum(importance_pct),
    .groups = "drop"
  ) |>
  arrange(desc(importance_pct))

# Display grouped importance
print(grouped_importance, n = Inf)

# Create chart
grouped_importance_plot <- grouped_importance |>
  ggplot(
    aes(
      x = reorder(original_predictor, importance_pct),
      y = importance_pct
    )
  ) +
  geom_col(fill = "#2563EB") +
  coord_flip() +
  labs(
    title = "Variable Importance by Original Predictor",
    subtitle = "Experimental Decision Tree — grouped dummy variables",
    x = NULL,
    y = "Share of total importance (%)"
  ) +
  theme_minimal(base_size = 12)

print(grouped_importance_plot)

# Verify importance totals
cat(
  "Total importance:",
  sum(grouped_importance$importance_pct),
  "%\n"
)


# STEP 28J.11 — SAVE FINAL MODEL INTERPRETATION FIGURES

dir.create(
  "outputs/figures",
  recursive = TRUE,
  showWarnings = FALSE
)

# Save grouped variable importance
ggsave(
  "outputs/figures/tree_grouped_variable_importance.png",
  plot = grouped_importance_plot,
  width = 10,
  height = 7,
  dpi = 300
)

# Save simplified decision tree
png(
  "outputs/figures/tree_major_splits.png",
  width = 14,
  height = 8,
  units = "in",
  res = 300
)

rpart.plot::rpart.plot(
  tree_simple_10,
  type = 2,
  extra = 101,
  fallen.leaves = TRUE,
  cex = 0.7,
  box.palette = "Blues",
  main = "Experimental Decision Tree — Major Predictive Splits"
)

dev.off()

# Verify files
file.exists(c(
  "outputs/figures/tree_grouped_variable_importance.png",
  "outputs/figures/tree_major_splits.png",
  "outputs/figures/best_model_actual_vs_predicted.png",
  "outputs/figures/best_model_residuals.png"
))


# ============================================================
# STEP 28K.1 — ZERO-DAY SENSITIVITY ANALYSIS
# ============================================================

library(tidyverse)
library(yardstick)

# Load predictions from our best-performing model
zero_day_predictions <- readRDS(
  "data/checkpoints/test_predictions_tree_experimental.rds"
)

# Create evaluation groups
zero_day_predictions <- zero_day_predictions |>
  mutate(
    evaluation_group = case_when(
      actual_days == 0 ~ "Zero-day cases",
      actual_days > 0 ~ "Non-zero-day cases"
    )
  )

# Calculate metrics for each group
calculate_metrics <- function(data, group_name) {

  tibble(
    group = group_name,
    n = nrow(data),
    rmse = yardstick::rmse_vec(
      truth = data$actual_days,
      estimate = data$pred
    ),
    mae = yardstick::mae_vec(
      truth = data$actual_days,
      estimate = data$pred
    ),
    r2_traditional = yardstick::rsq_trad_vec(
      truth = data$actual_days,
      estimate = data$pred
    ),
    mean_actual = mean(data$actual_days),
    mean_predicted = mean(data$pred)
  )
}

# Compare full sample and subgroups
zero_day_sensitivity <- bind_rows(

  calculate_metrics(
    zero_day_predictions,
    "All cases"
  ),

  calculate_metrics(
    filter(zero_day_predictions, actual_days > 0),
    "Non-zero-day cases"
  ),

  calculate_metrics(
    filter(zero_day_predictions, actual_days == 0),
    "Zero-day cases"
  )

)

# Display results
print(zero_day_sensitivity, width = Inf)

# Save results for modelling.qmd
saveRDS(
  zero_day_sensitivity,
  "data/checkpoints/zero_day_sensitivity.rds"
)






# ============================================================
# STEP 28K.2 — EXTREME-DURATION SENSITIVITY ANALYSIS
# ============================================================

library(tidyverse)
library(yardstick)

# Use predictions loaded by the checkpoint script
extreme_predictions <- best_predictions

# Function to calculate evaluation metrics
calculate_extreme_metrics <- function(data, group_name) {

  tibble(
    group = group_name,
    n = nrow(data),

    rmse = yardstick::rmse_vec(
      truth = data$actual_days,
      estimate = data$pred
    ),

    mae = yardstick::mae_vec(
      truth = data$actual_days,
      estimate = data$pred
    ),

    r2_traditional = yardstick::rsq_trad_vec(
      truth = data$actual_days,
      estimate = data$pred
    ),

    mean_actual = mean(data$actual_days),
    mean_predicted = mean(data$pred),

    mean_error = mean(data$actual_days - data$pred)
  )
}

# Compare duration groups
extreme_duration_sensitivity <- bind_rows(

  calculate_extreme_metrics(
    extreme_predictions,
    "All cases"
  ),

  calculate_extreme_metrics(
    filter(extreme_predictions, actual_days <= 2000),
    "Cases <= 2000 days"
  ),

  calculate_extreme_metrics(
    filter(extreme_predictions, actual_days > 2000),
    "Cases > 2000 days"
  ),

  calculate_extreme_metrics(
    filter(extreme_predictions, actual_days <= 730),
    "Cases <= 730 days"
  )
)

# Display results
print(extreme_duration_sensitivity, width = Inf)

# Save checkpoint
saveRDS(
  extreme_duration_sensitivity,
  "data/checkpoints/extreme_duration_sensitivity.rds"
)




# ============================================================
# STEP 28K.3A — VERIFY CATEGORICAL VARIABLES
# ============================================================

library(tidymodels)

# Extract the original held-out test data
test_data_check <- testing(case_split)

# Check available categorical predictors
categorical_variables <- c(
  "case_type_group",
  "state_name",
  "state_district",
  "criminal",
  "year"
)

# Show which variables are available
tibble(
  variable = categorical_variables,
  available = categorical_variables %in% names(test_data_check)
) |>
  print(n = Inf)

# Verify row counts
cat(
  "\nTest rows:", nrow(test_data_check),
  "\nPrediction rows:", nrow(best_predictions),
  "\n"
)



# ============================================================
# STEP 28K.3C — DIAGNOSE PREDICTION ALIGNMENT
# ============================================================

library(tidyverse)

# 1. Count matching and mismatching rows
alignment_diagnostic <- alignment_check |>
  summarise(
    total_rows = n(),
    matching_rows = sum(matches),
    mismatched_rows = sum(!matches),
    match_percentage = round(mean(matches) * 100, 2)
  )

print(alignment_diagnostic)

# 2. Display the first 10 mismatched rows
cat("\nFirst 10 mismatched rows:\n")

alignment_check |>
  filter(!matches) |>
  slice_head(n = 10) |>
  print(n = 10)

# 3. Check whether both datasets contain
#    the same distribution of actual durations

duration_distribution_check <- tibble(
  test_durations = sort(test_data_check$duration_days),
  prediction_durations = sort(best_predictions$actual_days)
)

cat(
  "\nDo both datasets contain identical duration values?",
  identical(
    duration_distribution_check$test_durations,
    duration_distribution_check$prediction_durations
  ),
  "\n"
)

# 4. Compare basic duration statistics
comparison_summary <- tibble(
  dataset = c("Test data", "Saved predictions"),
  rows = c(
    nrow(test_data_check),
    nrow(best_predictions)
  ),
  mean_duration = c(
    mean(test_data_check$duration_days),
    mean(best_predictions$actual_days)
  ),
  median_duration = c(
    median(test_data_check$duration_days),
    median(best_predictions$actual_days)
  )
)

print(comparison_summary)





# ============================================================
# STEP 28K.3D — VERIFY DURATION VALUES AND DATA TYPES
# ============================================================

# 1. Inspect data types
cat("Test duration type:\n")
print(class(test_data_check$duration_days))
print(typeof(test_data_check$duration_days))

cat("\nPrediction duration type:\n")
print(class(best_predictions$actual_days))
print(typeof(best_predictions$actual_days))

# 2. Compare numeric values with a small tolerance
test_values <- as.numeric(test_data_check$duration_days)
prediction_values <- as.numeric(best_predictions$actual_days)

numeric_matches <- !is.na(test_values) &
  !is.na(prediction_values) &
  abs(test_values - prediction_values) < 1e-8

# 3. Display corrected alignment summary
tibble(
  total_rows = length(numeric_matches),
  matching_rows = sum(numeric_matches),
  mismatched_rows = sum(!numeric_matches),
  match_percentage = round(mean(numeric_matches) * 100, 2)
) |>
  print()

# 4. Inspect first mismatches, if any
if (any(!numeric_matches)) {
  print(
    tibble(
      row = which(!numeric_matches),
      test_actual = test_values[!numeric_matches],
      prediction_actual = prediction_values[!numeric_matches]
    ) |>
      slice_head(n = 10)
  )
}




# ============================================================
# STEP 28K.3F — STATE-LEVEL ROBUSTNESS
# ============================================================

library(tidyverse)

# 1. Calculate performance by state
state_robustness <- categorical_predictions |>
  group_by(state_name) |>
  summarise(
    n = n(),
    mean_actual = mean(actual_days),
    mean_predicted = mean(predicted_days),
    mae = mean(abs(actual_days - predicted_days)),
    rmse = sqrt(mean((actual_days - predicted_days)^2)),
    mean_error = mean(actual_days - predicted_days),
    .groups = "drop"
  ) |>
  arrange(desc(n))

# 2. Display all state results
cat("\n========== STATE ROBUSTNESS ==========\n")
print(state_robustness, n = Inf, width = Inf)

# 3. Identify states with at least 1,000 test cases
state_robustness_large <- state_robustness |>
  filter(n >= 1000) |>
  arrange(desc(mae))

cat("\n========== STATES WITH >= 1000 CASES ==========\n")
print(state_robustness_large, n = Inf, width = Inf)

# 4. Save results
saveRDS(
  state_robustness,
  "data/checkpoints/state_robustness.rds"
)

saveRDS(
  state_robustness_large,
  "data/checkpoints/state_large_robustness.rds"
)



# ============================================================
# STEP 28K.4A — FILING-YEAR BIAS ANALYSIS
# ============================================================

library(tidyverse)

# 1. Calculate performance by filing year
filing_year_bias <- categorical_predictions |>
  group_by(year) |>
  summarise(
    n = n(),
    mean_actual = mean(actual_days),
    mean_predicted = mean(predicted_days),
    mae = mean(abs(actual_days - predicted_days)),
    rmse = sqrt(mean((actual_days - predicted_days)^2)),
    mean_error = mean(actual_days - predicted_days),
    .groups = "drop"
  ) |>
  arrange(year)

# 2. Display results
cat("\n========== FILING-YEAR PERFORMANCE ==========\n")

print(
  filing_year_bias,
  n = Inf,
  width = Inf
)

# 3. Save checkpoint
saveRDS(
  filing_year_bias,
  "data/checkpoints/filing_year_bias.rds"
)

# 4. Visualize actual vs predicted duration by year
filing_year_plot <- filing_year_bias |>
  select(
    year,
    mean_actual,
    mean_predicted
  ) |>
  pivot_longer(
    cols = c(mean_actual, mean_predicted),
    names_to = "duration_type",
    values_to = "mean_duration"
  ) |>
  mutate(
    duration_type = recode(
      duration_type,
      mean_actual = "Actual",
      mean_predicted = "Predicted"
    )
  ) |>
  ggplot(
    aes(
      x = year,
      y = mean_duration,
      color = duration_type,
      group = duration_type
    )
  ) +
  geom_line(linewidth = 1) +
  geom_point(size = 2) +
  labs(
    title = "Actual vs Predicted Case Duration by Filing Year",
    subtitle = "Experimental Decision Tree — Held-out test data",
    x = "Filing year",
    y = "Average case duration (days)",
    color = NULL
  ) +
  theme_minimal(base_size = 12)

print(filing_year_plot)





# ============================================================
# STEP 28K.4B — QUANTIFY FILING-YEAR BIAS
# ============================================================

library(tidyverse)

filing_year_bias_summary <- filing_year_bias |>
  mutate(
    underprediction_pct = if_else(
      mean_actual > 0,
      100 * mean_error / mean_actual,
      NA_real_
    )
  ) |>
  select(
    year,
    n,
    mean_actual,
    mean_predicted,
    mean_error,
    underprediction_pct,
    mae,
    rmse
  )

# Display exact year-level results
print(
  filing_year_bias_summary,
  n = Inf,
  width = Inf
)

# Check correlation between filing year and mean error
cat(
  "\nCorrelation between filing year and mean error:",
  round(
    cor(
      filing_year_bias_summary$year,
      filing_year_bias_summary$mean_error
    ),
    3
  ),
  "\n"
)

# Save checkpoint
saveRDS(
  filing_year_bias_summary,
  "data/checkpoints/filing_year_bias_summary.rds"
)




# 1. Verify year is included as a predictor
summary(recipe_experimental_check) |>
  dplyr::filter(variable == "year")

# 2. Display the fitted Decision Tree specification
workflows::extract_spec_parsnip(
  tree_experimental_check
)






# ============================================================
# STEP 28K.4D — EXPERIMENTAL RECIPE WITHOUT YEAR
# ============================================================

library(tidymodels)

# 1. Create a separate copy of the original recipe
recipe_experimental_no_year <- recipe_experimental_check

# 2. Remove year as a predictor
recipe_experimental_no_year <-
  recipe_experimental_no_year |>
  step_rm(year)

# 3. Verify the new recipe
print(recipe_experimental_no_year)

# 4. Confirm year is removed by the recipe
cat("\nYear removal step:\n")

print(
  recipe_experimental_no_year$steps[
    length(recipe_experimental_no_year$steps)
  ]
)

# 5. Save the new recipe checkpoint
saveRDS(
  recipe_experimental_no_year,
  "data/checkpoints/recipe_experimental_no_year.rds"
)



# ============================================================
# STEP 28K.4E — CORRECTED NO-YEAR WORKFLOW
# ============================================================

library(tidymodels)

# 1. Start with the original Experimental recipe
recipe_experimental_no_year <- recipe_experimental_check

# 2. Add a step to remove year
recipe_experimental_no_year <-
  recipe_experimental_no_year |>
  step_rm(year)

# 3. Move the removal step to the beginning
#    so year is excluded before preprocessing

last_step <- length(recipe_experimental_no_year$steps)

recipe_experimental_no_year$steps <- c(
  recipe_experimental_no_year$steps[last_step],
  recipe_experimental_no_year$steps[-last_step]
)

# 4. Extract original fitted tree specification
tree_spec_no_year <- workflows::extract_spec_parsnip(
  tree_experimental_check
)

# 5. Create new workflow
workflow_tree_no_year <- workflow() |>
  add_recipe(recipe_experimental_no_year) |>
  add_model(tree_spec_no_year)

# 6. Verify the recipe and workflow
print(recipe_experimental_no_year)
print(workflow_tree_no_year)

# 7. Save checkpoints
saveRDS(
  recipe_experimental_no_year,
  "data/checkpoints/recipe_experimental_no_year.rds"
)

saveRDS(
  workflow_tree_no_year,
  "data/checkpoints/workflow_tree_no_year.rds"
)





# ============================================================
# STEP 28K.4F — TRAIN EXPERIMENTAL TREE WITHOUT YEAR
# ============================================================

library(tidymodels)

# 1. Load the original Experimental training sample
train_no_year <- readRDS(
  "data/checkpoints/case_train_experimental_100k.rds"
)

# 2. Verify training sample
cat("Training observations:", nrow(train_no_year), "\n")

cat(
  "Year present in raw training data:",
  "year" %in% names(train_no_year),
  "\n"
)

# 3. Verify that year is removed by the recipe
cat(
  "First preprocessing step:",
  class(recipe_experimental_no_year$steps[[1]])[1],
  "\n"
)

stopifnot(
  inherits(
    recipe_experimental_no_year$steps[[1]],
    "step_rm"
  )
)

# 4. Fit the no-year Decision Tree
set.seed(681)

fitted_tree_no_year <- fit(
  workflow_tree_no_year,
  data = train_no_year
)

# 5. Verify fitted model
print(
  workflows::extract_fit_parsnip(
    fitted_tree_no_year
  )
)

# 6. Save checkpoint
saveRDS(
  fitted_tree_no_year,
  "data/checkpoints/fitted_tree_experimental_no_year.rds"
)

cat("\nNo-year Decision Tree trained and saved.\n")





# ============================================================
# STEP 28K.4G — NO-YEAR MODEL TEST PREDICTIONS
# ============================================================

library(tidymodels)

# 1. Load the held-out testing dataset
test_no_year <- testing(case_split)

cat("Test observations:", nrow(test_no_year), "\n")

stopifnot(nrow(test_no_year) == 179997)

# 2. Predict in batches to manage memory
batch_size <- 10000

batch_ids <- split(
  seq_len(nrow(test_no_year)),
  ceiling(seq_len(nrow(test_no_year)) / batch_size)
)

predicted_log <- numeric(nrow(test_no_year))

for (i in seq_along(batch_ids)) {

  rows <- batch_ids[[i]]

  batch_predictions <- predict(
    fitted_tree_no_year,
    new_data = test_no_year[rows, , drop = FALSE]
  )

  predicted_log[rows] <- batch_predictions$.pred

  cat(
    "Completed batch", i,
    "of", length(batch_ids), "\n"
  )
}

# 3. Convert predictions back to days
predicted_days_no_year <- expm1(predicted_log)

# 4. Create prediction dataset
predictions_no_year <- tibble(
  actual_days = test_no_year$duration_days,
  predicted_days = predicted_days_no_year
)

# 5. Verify results
stopifnot(
  nrow(predictions_no_year) == 179997,
  all(is.finite(predictions_no_year$predicted_days)),
  all(predictions_no_year$predicted_days >= 0)
)

print(head(predictions_no_year))

# 6. Save checkpoint
saveRDS(
  predictions_no_year,
  "data/checkpoints/test_predictions_tree_experimental_no_year.rds"
)

cat("\nNo-year test predictions saved successfully.\n")



# ============================================================
# STEP 28K.4H — ORIGINAL VS NO-YEAR MODEL
# ============================================================

library(dplyr)
library(tibble)

# 1. Load original and no-year predictions
original <- readRDS(
  "data/checkpoints/test_predictions_tree_experimental.rds"
)

no_year <- readRDS(
  "data/checkpoints/test_predictions_tree_experimental_no_year.rds"
)

# 2. Verify both models use the same test observations
stopifnot(
  nrow(original) == nrow(no_year),
  isTRUE(all.equal(
    original$actual_days,
    no_year$actual_days,
    tolerance = 1e-8
  ))
)

# 3. Define evaluation function
evaluate_model <- function(actual, predicted) {

  errors <- actual - predicted

  tibble(
    RMSE = sqrt(mean(errors^2)),
    MAE = mean(abs(errors)),
    R2 = 1 - sum(errors^2) /
      sum((actual - mean(actual))^2),
    Mean_Bias = mean(errors)
  )
}

# 4. Calculate model metrics
comparison_no_year <- bind_rows(
  evaluate_model(
    original$actual_days,
    original$pred
  ) |>
    mutate(Model = "Original Experimental Tree"),

  evaluate_model(
    no_year$actual_days,
    no_year$predicted_days
  ) |>
    mutate(Model = "Experimental Tree Without Year")
) |>
  select(Model, everything())

# 5. Display comparison
print(comparison_no_year, width = Inf)

# 6. Save results
saveRDS(
  comparison_no_year,
  "data/checkpoints/year_removal_sensitivity.rds"
)





# ============================================================
# STEP 28K.4J — SAVE FILING-YEAR SENSITIVITY SUMMARY
# ============================================================

year_sensitivity_summary <- comparison_no_year |>
  dplyr::mutate(
    RMSE = round(RMSE, 2),
    MAE = round(MAE, 2),
    R2 = round(R2, 4),
    Mean_Bias = round(Mean_Bias, 2)
  )

print(year_sensitivity_summary, width = Inf)

saveRDS(
  year_sensitivity_summary,
  "data/checkpoints/year_sensitivity_summary.rds"
)

cat("Filing-year sensitivity summary saved.\n")






# ============================================================
# Multicollinearity Assessment - Experimental Recipe
# ============================================================

library(dplyr)
library(recipes)
library(tidyr)

# Load the saved experimental training sample
case_train_experimental <- readRDS(
  "data/checkpoints/case_train_experimental_100k.rds"
)

# Load the corrected Experimental Recipe
recipe_experimental <- readRDS(
  "data/checkpoints/recipe_experimental_fixed.rds"
)

# Prepare the recipe using training data only
prepared_recipe <- prep(
  recipe_experimental,
  training = case_train_experimental,
  retain = FALSE
)

# Obtain the processed predictor matrix
processed_data <- bake(
  prepared_recipe,
  new_data = case_train_experimental
)

# Exclude the target variable
predictor_data <- processed_data |>
  select(-log_duration_days)

# Remove predictors with zero variance
predictor_data <- predictor_data |>
  select(where(~ is.numeric(.x) &&
                 all(is.finite(.x)) &&
                 sd(.x) > 0))

# Calculate the correlation matrix
predictor_matrix <- as.matrix(predictor_data)

correlation_matrix_vif <- cor(predictor_matrix)

# Calculate VIF using auxiliary regressions.
# QR decomposition handles collinear predictor columns.
vif_values <- vapply(
  seq_len(ncol(predictor_matrix)),
  function(j) {

    target_predictor <- predictor_matrix[, j]

    other_predictors <- predictor_matrix[, -j, drop = FALSE]

    auxiliary_model <- lm.fit(
      x = cbind(Intercept = 1, other_predictors),
      y = target_predictor
    )

    residual_variance <- sum(auxiliary_model$residuals^2)

    total_variance <- sum(
      (target_predictor - mean(target_predictor))^2
    )

    r_squared <- 1 - residual_variance / total_variance

    if (r_squared >= 1 - 1e-10) {
      return(Inf)
    }

    1 / (1 - r_squared)
  },
  numeric(1)
)

# Create VIF results
vif_results <- data.frame(
  Predictor = colnames(predictor_matrix),
  VIF = vif_values
) |>
  mutate(
    Assessment = case_when(
      is.infinite(VIF) ~ "Perfect / Near-Perfect Collinearity",
      VIF >= 10 ~ "High",
      VIF >= 5 ~ "Moderate",
      TRUE ~ "Low"
    )
  ) |>
  arrange(desc(VIF))

# Display the highest VIF values
print(head(vif_results, 20))

# Save results for the Quarto report
saveRDS(
  vif_results,
  "data/checkpoints/experimental_vif_results.rds"
)

