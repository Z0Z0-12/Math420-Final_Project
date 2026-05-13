cat("01_load_clean.R: loading packages...\n")

library(tidyverse)
library(readr)
library(stringr)

set.seed(42)

data_dir <- "data"
output_file <- file.path(data_dir, "postings_clean.csv")

valid_states <- c(
  state.abb,
  "DC"
)

state_lookup <- c(
  setNames(state.abb, state.name),
  "District of Columbia" = "DC"
)

cat("Loading postings.csv...\n")

postings <- read_csv(
  file.path(data_dir, "postings.csv"),
  na = c("", "NA", "N/A"),
  show_col_types = FALSE,
  col_select = any_of(c(
    "job_id", "company_name", "title", "description",
    "max_salary", "med_salary", "min_salary", "pay_period",
    "location", "company_id", "remote_allowed",
    "formatted_experience_level", "formatted_work_type"
  ))
)

cat("Cleaning locations and salary fields...\n")

postings_salary <- postings %>%
  mutate(
    state_abbr = str_extract(location, "[A-Z]{2}$"),
    pay_period = na_if(pay_period, "")
  ) %>%
  filter(
    state_abbr %in% valid_states,
    !is.na(pay_period),
    !is.na(min_salary) | !is.na(max_salary)
  ) %>%
  mutate(
    min_annual = case_when(
      pay_period == "HOURLY" ~ min_salary * 40 * 52,
      pay_period == "MONTHLY" ~ min_salary * 12,
      pay_period == "YEARLY" ~ min_salary,
      TRUE ~ NA_real_
    ),
    max_annual = case_when(
      pay_period == "HOURLY" ~ max_salary * 40 * 52,
      pay_period == "MONTHLY" ~ max_salary * 12,
      pay_period == "YEARLY" ~ max_salary,
      TRUE ~ NA_real_
    ),
    salary_mid = case_when(
      !is.na(min_annual) & !is.na(max_annual) ~ (min_annual + max_annual) / 2,
      !is.na(min_annual) ~ min_annual,
      !is.na(max_annual) ~ max_annual,
      TRUE ~ NA_real_
    )
  ) %>%
  filter(!is.na(salary_mid), salary_mid > 0)

cat("Loading BEA Regional Price Parities from Table.csv...\n")

rpp <- read_csv(
  file.path(data_dir, "Table.csv"),
  skip = 3,
  na = c("", "NA", "N/A"),
  show_col_types = FALSE
) %>%
  rename(
    GeoFIPS = 1,
    GeoName = 2,
    rpp_2022 = 3,
    rpp_2023 = 4,
    rpp_2024 = 5
  ) %>%
  filter(
    !is.na(GeoName),
    GeoName != "",
    !str_detect(GeoName, "Legend"),
    GeoName != "United States"
  ) %>%
  mutate(
    state_abbr = unname(state_lookup[GeoName]),
    rpp = as.numeric(rpp_2023)
  ) %>%
  filter(!is.na(state_abbr), !is.na(rpp)) %>%
  select(state_abbr, rpp)

cat("Merging RPP values and calculating real salaries...\n")

postings_clean <- postings_salary %>%
  left_join(rpp, by = "state_abbr") %>%
  filter(!is.na(rpp), rpp > 0) %>%
  mutate(
    salary_adj = salary_mid / (rpp / 100),
    log_salary_adj = log(salary_adj),
    log_salary_nom = log(salary_mid)
  )

log_mean <- mean(postings_clean$log_salary_adj, na.rm = TRUE)
log_sd <- sd(postings_clean$log_salary_adj, na.rm = TRUE)

postings_clean <- postings_clean %>%
  filter(
    !is.na(log_salary_adj),
    log_salary_adj >= log_mean - 3 * log_sd,
    log_salary_adj <= log_mean + 3 * log_sd
  )

cat("Loading and merging industries...\n")

industries <- read_csv(
  file.path(data_dir, "industries.csv"),
  show_col_types = FALSE
)

job_industries <- read_csv(
  file.path(data_dir, "job_industries.csv"),
  show_col_types = FALSE
) %>%
  left_join(industries, by = "industry_id") %>%
  group_by(job_id) %>%
  summarize(
    industry_name = first(na.omit(industry_name)),
    .groups = "drop"
  )

postings_clean <- postings_clean %>%
  left_join(job_industries, by = "job_id")

cat("Creating binary features for the top 20 skills...\n")

top_skills <- read_csv(
  file.path(data_dir, "job_skills.csv"),
  show_col_types = FALSE
) %>%
  count(skill_abr, sort = TRUE) %>%
  slice_head(n = 20) %>%
  pull(skill_abr)

skills_wide <- read_csv(
  file.path(data_dir, "job_skills.csv"),
  show_col_types = FALSE
) %>%
  filter(skill_abr %in% top_skills) %>%
  mutate(
    skill_col = paste0("skill_", str_replace_all(skill_abr, "[^A-Za-z0-9]", "_")),
    has_skill = 1L
  ) %>%
  distinct(job_id, skill_col, .keep_all = TRUE) %>%
  select(job_id, skill_col, has_skill) %>%
  pivot_wider(
    names_from = skill_col,
    values_from = has_skill,
    values_fill = 0
  )

postings_clean <- postings_clean %>%
  left_join(skills_wide, by = "job_id")

skill_cols <- names(postings_clean)[str_detect(names(postings_clean), "^skill_")]

postings_clean <- postings_clean %>%
  mutate(
    across(all_of(skill_cols), ~ replace_na(.x, 0L)),
    formatted_experience_level = na_if(formatted_experience_level, ""),
    formatted_experience_level = factor(formatted_experience_level),
    remote_flag = if_else(!is.na(remote_allowed) & remote_allowed == 1, 1L, 0L)
  )

cat("Saving cleaned dataset to data/postings_clean.csv...\n")

write_csv(postings_clean, output_file)

cat("\nCleaning summary\n")
cat("Rows:", nrow(postings_clean), "\n")
cat("States represented:", n_distinct(postings_clean$state_abbr), "\n")
cat(
  "Adjusted salary range:",
  scales::dollar(min(postings_clean$salary_adj, na.rm = TRUE)),
  "to",
  scales::dollar(max(postings_clean$salary_adj, na.rm = TRUE)),
  "\n"
)
