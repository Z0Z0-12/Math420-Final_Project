cat("03_regression.R: loading packages...\n")

library(tidyverse)
library(readr)
library(glmnet)
library(caret)
library(scales)

set.seed(42)

data_dir <- "data"
output_dir <- "output"
dir.create(output_dir, showWarnings = FALSE)

rmse <- function(actual, predicted) {
  sqrt(mean((actual - predicted)^2, na.rm = TRUE))
}

r_squared <- function(actual, predicted) {
  1 - sum((actual - predicted)^2, na.rm = TRUE) / sum((actual - mean(actual, na.rm = TRUE))^2, na.rm = TRUE)
}

cat("Loading cleaned postings...\n")

postings <- read_csv(
  file.path(data_dir, "postings_clean.csv"),
  show_col_types = FALSE
) %>%
  mutate(
    industry_name = replace_na(industry_name, "Missing"),
    formatted_experience_level = replace_na(formatted_experience_level, "Missing")
  )

cat("Target encoding state and industry variables...\n")

state_encoding <- postings %>%
  group_by(state_abbr) %>%
  summarize(state_te = mean(log_salary_adj, na.rm = TRUE), .groups = "drop")

industry_encoding <- postings %>%
  group_by(industry_name) %>%
  summarize(industry_te = mean(log_salary_adj, na.rm = TRUE), .groups = "drop")

skill_cols <- names(postings)[str_detect(names(postings), "^skill_")]

model_data <- postings %>%
  left_join(state_encoding, by = "state_abbr") %>%
  left_join(industry_encoding, by = "industry_name") %>%
  mutate(
    formatted_experience_level = factor(formatted_experience_level),
    remote_flag = replace_na(remote_flag, 0L)
  ) %>%
  select(
    log_salary_adj,
    state_te,
    industry_te,
    formatted_experience_level,
    remote_flag,
    all_of(skill_cols)
  ) %>%
  drop_na()

cat("Rows used for regression:", nrow(model_data), "\n")

train_index <- createDataPartition(model_data$log_salary_adj, p = 0.80, list = FALSE)
train_data <- model_data[train_index, ]
test_data <- model_data[-train_index, ]

cat("Creating model matrices...\n")

x_train <- model.matrix(log_salary_adj ~ ., data = train_data)[, -1]
x_test <- model.matrix(log_salary_adj ~ ., data = test_data)[, -1]
y_train <- train_data$log_salary_adj
y_test <- test_data$log_salary_adj

cat("Fitting linear regression...\n")

lm_fit <- lm(log_salary_adj ~ ., data = train_data)
lm_pred <- predict(lm_fit, newdata = test_data)

lm_rmse <- rmse(y_test, lm_pred)
lm_r2 <- r_squared(y_test, lm_pred)

cat("Fitting ridge regression...\n")

ridge_cv <- cv.glmnet(x_train, y_train, alpha = 0)
ridge_pred <- as.numeric(predict(ridge_cv, newx = x_test, s = "lambda.min"))

ridge_rmse <- rmse(y_test, ridge_pred)
ridge_r2 <- r_squared(y_test, ridge_pred)

cat("Fitting lasso regression...\n")

lasso_cv <- cv.glmnet(x_train, y_train, alpha = 1)
lasso_pred <- as.numeric(predict(lasso_cv, newx = x_test, s = "lambda.min"))

lasso_rmse <- rmse(y_test, lasso_pred)
lasso_r2 <- r_squared(y_test, lasso_pred)

comparison <- tibble(
  Model = c("Linear Regression", "Ridge Regression", "Lasso Regression"),
  RMSE = c(lm_rmse, ridge_rmse, lasso_rmse),
  R2 = c(lm_r2, ridge_r2, lasso_r2)
)

cat("\nRegression model comparison\n")
print(comparison)
write_csv(comparison, file.path(output_dir, "regression_model_comparison.csv"))

cat("Extracting non-zero lasso coefficients...\n")

lasso_coefficients <- coef(lasso_cv, s = "lambda.min") %>%
  as.matrix() %>%
  as.data.frame() %>%
  rownames_to_column("Feature") %>%
  rename(Coefficient = 2) %>%
  filter(Coefficient != 0, Feature != "(Intercept)") %>%
  arrange(desc(abs(Coefficient)))

print(lasso_coefficients)
write_csv(lasso_coefficients, file.path(output_dir, "lasso_nonzero_coefficients.csv"))

png(file.path(output_dir, "lasso_cv_curve.png"), width = 900, height = 700)
plot(lasso_cv)
dev.off()

top_lasso <- lasso_coefficients %>%
  slice_max(abs(Coefficient), n = 15) %>%
  mutate(Feature = fct_reorder(Feature, Coefficient))

p_lasso <- ggplot(top_lasso, aes(x = Coefficient, y = Feature, fill = Coefficient > 0)) +
  geom_col() +
  scale_fill_manual(values = c("TRUE" = "#0f766e", "FALSE" = "#b91c1c"), guide = "none") +
  labs(
    title = "Top 15 Lasso Coefficients for Adjusted Salary",
    x = "Coefficient",
    y = "Feature"
  ) +
  theme_minimal()

ggsave(file.path(output_dir, "top_lasso_coefficients.png"), p_lasso, width = 9, height = 6, dpi = 300)

cat("Regression analysis complete. Results saved in output/.\n")
