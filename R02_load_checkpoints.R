
# ============================================================
# OMIS 681 — MILESTONE 2
# CENTRALIZED MODEL CHECKPOINT LOADER
# ============================================================

# Run from the project root in RStudio

library(tidyverse)

checkpoint_dir <- "data/checkpoints"

stopifnot(dir.exists(checkpoint_dir))

# ------------------------------------------------------------
# 1. INVENTORY ALL CHECKPOINTS
# ------------------------------------------------------------

checkpoint_files <- list.files(
  checkpoint_dir,
  pattern = "\\.rds$",
  full.names = TRUE
)

checkpoint_inventory <- tibble(
  checkpoint = basename(checkpoint_files),
  size_mb = round(
    file.info(checkpoint_files)$size / 1024^2, 2
  )
) |>
  arrange(checkpoint)

cat("\nTotal checkpoint files:",
    nrow(checkpoint_inventory), "\n")

# ------------------------------------------------------------
# 2. SAFE CHECKPOINT LOADER
# ------------------------------------------------------------

load_checkpoint <- function(filename) {

  path <- file.path(checkpoint_dir, filename)

  if (!file.exists(path)) {
    message("Not yet available: ", filename)
    return(NULL)
  }

  message("Loading: ", filename)
  readRDS(path)
}

# ------------------------------------------------------------
# 3. DATA SPLIT AND MODEL COMPARISON
# ------------------------------------------------------------

case_split <- load_checkpoint(
  "case_split.rds"
)

model_comparison_16 <- load_checkpoint(
  "model_comparison_16_final.rds"
)

# ------------------------------------------------------------
# 4. BEST MODEL EVALUATION
# ------------------------------------------------------------

best_predictions <- load_checkpoint(
  "test_predictions_tree_experimental.rds"
)

best_model_error_summary <- load_checkpoint(
  "best_model_error_summary.rds"
)

best_model_duration_error_summary <- load_checkpoint(
  "best_model_duration_error_summary.rds"
)

# ------------------------------------------------------------
# 5. SENSITIVITY AND ROBUSTNESS CHECKPOINTS
# ------------------------------------------------------------

# Automatically load saved analysis summaries
# as we complete Step 28.

robustness_files <- checkpoint_files[
  grepl(
    "sensitivity|robustness|bias",
    basename(checkpoint_files),
    ignore.case = TRUE
  )
]

robustness_results <- setNames(
  lapply(robustness_files, readRDS),
  tools::file_path_sans_ext(
    basename(robustness_files)
  )
)

# Convenient access to zero-day results
zero_day_sensitivity <- robustness_results[[
  "zero_day_sensitivity"
]]

# ------------------------------------------------------------
# 6. INVENTORY FITTED MODELS
# ------------------------------------------------------------

# Do not load all fitted models:
# some linear model checkpoints are very large.

fitted_model_files <- checkpoint_files[
  grepl(
    "^fitted_",
    basename(checkpoint_files)
  )
]

cat("\nFitted model checkpoints found:",
    length(fitted_model_files), "\n")

# ------------------------------------------------------------
# 7. SUMMARY
# ------------------------------------------------------------

cat("\n========== CHECKPOINT SUMMARY ==========\n")

cat("Total checkpoint files:",
    length(checkpoint_files), "\n")

cat("Model comparison available:",
    !is.null(model_comparison_16), "\n")

cat("Best model predictions available:",
    !is.null(best_predictions), "\n")

cat("Zero-day sensitivity available:",
    !is.null(zero_day_sensitivity), "\n")

cat("Robustness summaries available:",
    length(robustness_results), "\n")

cat("Fitted model files:",
    length(fitted_model_files), "\n")

cat("========================================\n")

# Display saved robustness results
print(names(robustness_results))

# Display checkpoint inventory
print(checkpoint_inventory, n = Inf)
