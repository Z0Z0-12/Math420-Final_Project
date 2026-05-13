cat("02_eda.R: loading packages...\n")

library(tidyverse)
library(readr)
library(stringr)
library(usmap)
library(scales)
library(corrplot)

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
    state = state_abbr,
    remote_label = if_else(remote_flag == 1, "Remote", "On-site"),
    formatted_experience_level = replace_na(formatted_experience_level, "Missing"),
    industry_name = replace_na(industry_name, "Missing")
  )

cat("Creating state salary summaries...\n")

state_salary <- postings %>%
  group_by(state) %>%
  summarize(
    median_nominal = median(salary_mid, na.rm = TRUE),
    median_adjusted = median(salary_adj, na.rm = TRUE),
    n = n(),
    .groups = "drop"
  )

map_data <- state_salary %>%
  select(state, median_nominal, median_adjusted) %>%
  pivot_longer(
    cols = c(median_nominal, median_adjusted),
    names_to = "salary_type",
    values_to = "values"
  ) %>%
  mutate(
    salary_type = recode(
      salary_type,
      median_nominal = "Median nominal salary",
      median_adjusted = "Median adjusted salary"
    )
  )

salary_maps <- plot_usmap(
  data = map_data,
  values = "values",
  regions = "states"
) +
  facet_wrap(~ salary_type) +
  scale_fill_continuous(
    low = "#dbeafe",
    high = "#0f766e",
    label = dollar,
    name = "Median salary"
  ) +
  labs(title = "Median Salary by State: Nominal vs Cost-of-Living Adjusted") +
  theme_minimal()

ggsave(
  file.path(output_dir, "state_salary_maps.png"),
  salary_maps,
  width = 13,
  height = 6,
  dpi = 300
)

cat("Creating top and bottom adjusted salary bar chart...\n")

national_median <- median(postings$salary_adj, na.rm = TRUE)

top_bottom_states <- bind_rows(
  state_salary %>% slice_max(median_adjusted, n = 10),
  state_salary %>% slice_min(median_adjusted, n = 10)
) %>%
  distinct(state, .keep_all = TRUE) %>%
  mutate(
    above_national = if_else(median_adjusted >= national_median, "Above national median", "Below national median"),
    state = fct_reorder(state, median_adjusted)
  )

p_top_bottom <- ggplot(top_bottom_states, aes(x = median_adjusted, y = state, fill = above_national)) +
  geom_col() +
  scale_x_continuous(labels = dollar) +
  scale_fill_manual(values = c("Above national median" = "#0f766e", "Below national median" = "#b91c1c")) +
  labs(
    title = "Top 10 and Bottom 10 States by Median Adjusted Salary",
    x = "Median adjusted salary",
    y = "State",
    fill = NULL
  ) +
  theme_minimal()

ggsave(
  file.path(output_dir, "top_bottom_states_adjusted_salary.png"),
  p_top_bottom,
  width = 9,
  height = 7,
  dpi = 300
)

cat("Creating rank shift table...\n")

rank_shift <- state_salary %>%
  mutate(
    nominal_rank = min_rank(desc(median_nominal)),
    adjusted_rank = min_rank(desc(median_adjusted)),
    rank_change = nominal_rank - adjusted_rank
  ) %>%
  arrange(adjusted_rank)

print(rank_shift)
write_csv(rank_shift, file.path(output_dir, "state_rank_shift.csv"))

cat("Creating experience level boxplot...\n")

p_experience <- ggplot(postings, aes(x = fct_infreq(formatted_experience_level), y = salary_adj)) +
  geom_boxplot(fill = "#38bdf8", alpha = 0.75, outlier.alpha = 0.2) +
  scale_y_log10(labels = dollar) +
  coord_flip() +
  labs(
    title = "Adjusted Salary by Experience Level",
    x = "Experience level",
    y = "Adjusted salary, log scale"
  ) +
  theme_minimal()

ggsave(file.path(output_dir, "adjusted_salary_by_experience.png"), p_experience, width = 9, height = 6, dpi = 300)

cat("Creating remote vs on-site boxplot...\n")

p_remote <- ggplot(postings, aes(x = remote_label, y = salary_adj, fill = remote_label)) +
  geom_boxplot(alpha = 0.75, outlier.alpha = 0.2) +
  scale_y_log10(labels = dollar) +
  scale_fill_manual(values = c("Remote" = "#0f766e", "On-site" = "#64748b")) +
  labs(
    title = "Adjusted Salary for Remote vs On-Site Postings",
    x = NULL,
    y = "Adjusted salary, log scale",
    fill = NULL
  ) +
  theme_minimal()

ggsave(file.path(output_dir, "adjusted_salary_remote_vs_onsite.png"), p_remote, width = 7, height = 5, dpi = 300)

cat("Creating industry boxplot...\n")

top_industries <- postings %>%
  filter(industry_name != "Missing") %>%
  count(industry_name, sort = TRUE) %>%
  slice_head(n = 10) %>%
  pull(industry_name)

p_industry <- postings %>%
  filter(industry_name %in% top_industries) %>%
  ggplot(aes(x = fct_reorder(industry_name, salary_adj, median), y = salary_adj)) +
  geom_boxplot(fill = "#a3e635", alpha = 0.75, outlier.alpha = 0.2) +
  scale_y_log10(labels = dollar) +
  coord_flip() +
  labs(
    title = "Adjusted Salary by Top 10 Most Common Industries",
    x = "Industry",
    y = "Adjusted salary, log scale"
  ) +
  theme_minimal()

ggsave(file.path(output_dir, "adjusted_salary_by_industry.png"), p_industry, width = 10, height = 7, dpi = 300)

cat("Creating numeric correlation heatmap...\n")

numeric_predictors <- postings %>%
  select(where(is.numeric)) %>%
  select(any_of(c("salary_mid", "salary_adj", "log_salary_nom", "log_salary_adj", "rpp", "remote_flag")), starts_with("skill_")) %>%
  select(where(~ sd(.x, na.rm = TRUE) > 0))

corr_matrix <- cor(numeric_predictors, use = "pairwise.complete.obs")

png(file.path(output_dir, "numeric_predictor_correlation_heatmap.png"), width = 1100, height = 900)
corrplot(corr_matrix, method = "color", type = "upper", tl.cex = 0.7, tl.col = "black")
dev.off()

cat("Creating salary disclosure check by state...\n")

valid_states <- c(state.abb, "DC")

raw_disclosure <- read_csv(
  file.path(data_dir, "postings.csv"),
  na = c("", "NA", "N/A"),
  show_col_types = FALSE,
  col_select = any_of(c("location", "min_salary", "max_salary"))
) %>%
  mutate(
    state = str_extract(location, "[A-Z]{2}$"),
    has_salary = !is.na(min_salary) | !is.na(max_salary)
  ) %>%
  filter(state %in% valid_states) %>%
  group_by(state) %>%
  summarize(
    total_postings = n(),
    postings_with_salary = sum(has_salary),
    salary_pct = postings_with_salary / total_postings,
    .groups = "drop"
  )

p_disclosure <- ggplot(raw_disclosure, aes(x = fct_reorder(state, salary_pct), y = salary_pct)) +
  geom_col(fill = "#2563eb") +
  scale_y_continuous(labels = percent) +
  coord_flip() +
  labs(
    title = "Percent of Postings with Salary Data by State",
    x = "State",
    y = "Percent with salary data"
  ) +
  theme_minimal()

ggsave(file.path(output_dir, "salary_disclosure_by_state.png"), p_disclosure, width = 9, height = 11, dpi = 300)

write_csv(raw_disclosure, file.path(output_dir, "salary_disclosure_by_state.csv"))

cat("EDA complete. Plots and tables saved in output/.\n")
