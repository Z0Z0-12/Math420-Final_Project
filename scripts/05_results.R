cat("05_results.R: loading packages...\n")

library(tidyverse)
library(readr)
library(scales)

set.seed(42)

data_dir <- "data"
output_dir <- "output"
dir.create(output_dir, showWarnings = FALSE)

cat("Loading cleaned postings...\n")

postings <- read_csv(
  file.path(data_dir, "postings_clean.csv"),
  show_col_types = FALSE
) %>%
  mutate(
    remote_label = if_else(remote_flag == 1, "Remote", "On-site")
  )

cat("Creating corrected state salary ranking table...\n")

state_ranking <- postings %>%
  group_by(state_abbr) %>%
  summarize(
    State = first(state_abbr),
    Median_Nominal = median(salary_mid, na.rm = TRUE),
    Median_Adjusted = median(salary_adj, na.rm = TRUE),
    RPP = median(rpp, na.rm = TRUE),
    Jobs = n(),
    .groups = "drop"
  ) %>%
  mutate(
    Nominal_Rank = min_rank(desc(Median_Nominal)),
    Adjusted_Rank = min_rank(desc(Median_Adjusted)),
    Rank_Change = Nominal_Rank - Adjusted_Rank
  ) %>%
  select(State, Median_Nominal, Nominal_Rank, Median_Adjusted, Adjusted_Rank, Rank_Change, RPP, Jobs) %>%
  arrange(Adjusted_Rank)

write_csv(state_ranking, file.path(output_dir, "corrected_state_salary_ranking.csv"))

cat("\nTop 15 states by adjusted salary\n")
print(state_ranking %>% slice_head(n = 15))

cat("\nBottom 15 states by adjusted salary\n")
print(state_ranking %>% slice_tail(n = 15))

cat("\nChecking remote vs on-site geographic variation...\n")

remote_variation <- postings %>%
  group_by(remote_label, state_abbr) %>%
  summarize(
    median_adjusted = median(salary_adj, na.rm = TRUE),
    n = n(),
    .groups = "drop"
  ) %>%
  filter(n >= 5) %>%
  group_by(remote_label) %>%
  summarize(
    state_median_sd = sd(median_adjusted, na.rm = TRUE),
    states_counted = n(),
    .groups = "drop"
  )

print(remote_variation)
write_csv(remote_variation, file.path(output_dir, "remote_vs_onsite_geographic_variation.csv"))

remote_sd <- remote_variation %>% filter(remote_label == "Remote") %>% pull(state_median_sd)
onsite_sd <- remote_variation %>% filter(remote_label == "On-site") %>% pull(state_median_sd)

if (length(remote_sd) == 1 && length(onsite_sd) == 1) {
  if (remote_sd < onsite_sd) {
    cat("Remote postings show less geographic salary variation than on-site postings.\n")
  } else {
    cat("Remote postings do not show less geographic salary variation than on-site postings in this sample.\n")
  }
}

cat("\nCombining model performance summaries...\n")

regression_results <- file.path(output_dir, "regression_model_comparison.csv")
classification_results <- file.path(output_dir, "classification_model_comparison.csv")

if (file.exists(regression_results)) {
  regression_summary <- read_csv(regression_results, show_col_types = FALSE) %>%
    mutate(Task = "Regression") %>%
    select(Task, everything())
} else {
  regression_summary <- tibble(Task = character(), Model = character())
  cat("Regression results file was not found. Run scripts/03_regression.R first.\n")
}

if (file.exists(classification_results)) {
  classification_summary <- read_csv(classification_results, show_col_types = FALSE) %>%
    mutate(Task = "Classification") %>%
    select(Task, everything())
} else {
  classification_summary <- tibble(Task = character(), Model = character())
  cat("Classification results file was not found. Run scripts/04_classification.R first.\n")
}

model_summary <- bind_rows(
  regression_summary,
  classification_summary
)

print(model_summary)
write_csv(model_summary, file.path(output_dir, "model_performance_summary.csv"))

cat("\nKey findings summary\n")

biggest_moves_up <- state_ranking %>%
  slice_max(Rank_Change, n = 5) %>%
  select(State, Rank_Change, Nominal_Rank, Adjusted_Rank)

biggest_moves_down <- state_ranking %>%
  slice_min(Rank_Change, n = 5) %>%
  select(State, Rank_Change, Nominal_Rank, Adjusted_Rank)

cat("States that moved up the most after cost-of-living adjustment:\n")
print(biggest_moves_up)

cat("States that moved down the most after cost-of-living adjustment:\n")
print(biggest_moves_down)

lasso_file <- file.path(output_dir, "lasso_nonzero_coefficients.csv")

if (file.exists(lasso_file)) {
  lasso_coef <- read_csv(lasso_file, show_col_types = FALSE)

  state_strength <- lasso_coef %>%
    filter(Feature == "state_te") %>%
    summarize(max_abs = max(abs(Coefficient), na.rm = TRUE)) %>%
    pull(max_abs)

  experience_strength <- lasso_coef %>%
    filter(str_detect(Feature, "formatted_experience_level")) %>%
    summarize(max_abs = max(abs(Coefficient), na.rm = TRUE)) %>%
    pull(max_abs)

  cat("Largest state-related Lasso coefficient magnitude:", state_strength, "\n")
  cat("Largest experience-level Lasso coefficient magnitude:", experience_strength, "\n")

  if (length(state_strength) == 1 && length(experience_strength) == 1) {
    if (state_strength > experience_strength) {
      cat("In the Lasso model, state has the larger coefficient magnitude.\n")
    } else {
      cat("In the Lasso model, experience level has the larger coefficient magnitude.\n")
    }
  }
} else {
  cat("Lasso coefficient file was not found. Run scripts/03_regression.R first.\n")
}

cat("Final results script complete. Tables saved in output/.\n")
