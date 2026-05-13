cat("04_classification.R: loading packages...\n")

library(tidyverse)
library(readr)
library(caret)
library(pROC)
library(rpart)
library(rpart.plot)

set.seed(42)

data_dir <- "data"
output_dir <- "output"
dir.create(output_dir, showWarnings = FALSE)

calc_f1 <- function(conf_matrix) {
  precision <- conf_matrix$byClass["Precision"]
  recall <- conf_matrix$byClass["Recall"]
  if (is.na(precision) || is.na(recall) || precision + recall == 0) {
    return(NA_real_)
  }
  2 * precision * recall / (precision + recall)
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

salary_cutoff <- quantile(postings$salary_adj, 0.75, na.rm = TRUE)

postings <- postings %>%
  mutate(
    high_value = factor(
      if_else(salary_adj >= salary_cutoff, "1", "0"),
      levels = c("0", "1")
    )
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
    high_value,
    state_te,
    industry_te,
    formatted_experience_level,
    remote_flag,
    all_of(skill_cols)
  ) %>%
  drop_na()

cat("Rows used for classification:", nrow(model_data), "\n")

train_index <- createDataPartition(model_data$high_value, p = 0.80, list = FALSE)
train_data <- model_data[train_index, ]
test_data <- model_data[-train_index, ]

cat("Fitting logistic regression...\n")

logistic_fit <- glm(high_value ~ ., data = train_data, family = binomial)
logistic_prob <- predict(logistic_fit, newdata = test_data, type = "response")
logistic_class <- factor(if_else(logistic_prob >= 0.5, "1", "0"), levels = c("0", "1"))

logistic_cm <- confusionMatrix(logistic_class, test_data$high_value, positive = "1")
logistic_auc <- as.numeric(auc(roc(test_data$high_value, logistic_prob, levels = c("0", "1"), direction = "<")))

cat("Fitting decision tree...\n")

tree_fit <- rpart(high_value ~ ., data = train_data, method = "class")

png(file.path(output_dir, "decision_tree_plot.png"), width = 1200, height = 850)
rpart.plot(tree_fit, main = "Decision Tree for High-Value Salary Classification")
dev.off()

tree_prob <- predict(tree_fit, newdata = test_data, type = "prob")[, "1"]
tree_class <- factor(if_else(tree_prob >= 0.5, "1", "0"), levels = c("0", "1"))

tree_cm <- confusionMatrix(tree_class, test_data$high_value, positive = "1")
tree_auc <- as.numeric(auc(roc(test_data$high_value, tree_prob, levels = c("0", "1"), direction = "<")))

model_results <- tibble(
  Model = c("Logistic Regression", "Decision Tree"),
  Accuracy = c(
    logistic_cm$overall["Accuracy"],
    tree_cm$overall["Accuracy"]
  ),
  F1 = c(
    calc_f1(logistic_cm),
    calc_f1(tree_cm)
  ),
  AUC = c(logistic_auc, tree_auc)
)

roc_list <- list(
  "Logistic Regression" = roc(test_data$high_value, logistic_prob, levels = c("0", "1"), direction = "<"),
  "Decision Tree" = roc(test_data$high_value, tree_prob, levels = c("0", "1"), direction = "<")
)

cat("Checking whether randomForest is available...\n")

if (requireNamespace("randomForest", quietly = TRUE)) {
  library(randomForest)
  cat("Fitting random forest...\n")

  rf_fit <- randomForest(high_value ~ ., data = train_data, ntree = 300)
  rf_prob <- predict(rf_fit, newdata = test_data, type = "prob")[, "1"]
  rf_class <- factor(if_else(rf_prob >= 0.5, "1", "0"), levels = c("0", "1"))

  rf_cm <- confusionMatrix(rf_class, test_data$high_value, positive = "1")
  rf_auc <- as.numeric(auc(roc(test_data$high_value, rf_prob, levels = c("0", "1"), direction = "<")))

  model_results <- bind_rows(
    model_results,
    tibble(
      Model = "Random Forest",
      Accuracy = rf_cm$overall["Accuracy"],
      F1 = calc_f1(rf_cm),
      AUC = rf_auc
    )
  )

  roc_list[["Random Forest"]] <- roc(test_data$high_value, rf_prob, levels = c("0", "1"), direction = "<")
} else {
  cat("randomForest package is not installed, so the optional random forest model was skipped.\n")
}

cat("\nClassification model comparison\n")
print(model_results)
write_csv(model_results, file.path(output_dir, "classification_model_comparison.csv"))

png(file.path(output_dir, "classification_roc_curves.png"), width = 900, height = 700)
plot(roc_list[[1]], col = "#0f766e", lwd = 2, main = "ROC Curves for High-Value Classification")
if (length(roc_list) >= 2) {
  for (i in 2:length(roc_list)) {
    plot(roc_list[[i]], add = TRUE, col = c("#b91c1c", "#2563eb", "#7c3aed")[i - 1], lwd = 2)
  }
}
legend("bottomright", legend = names(roc_list), col = c("#0f766e", "#b91c1c", "#2563eb")[seq_along(roc_list)], lwd = 2)
dev.off()

cat("Logistic regression coefficient table\n")

logistic_coef <- summary(logistic_fit)$coefficients %>%
  as.data.frame() %>%
  rownames_to_column("Feature") %>%
  rename(
    Estimate = Estimate,
    Std_Error = `Std. Error`,
    z_value = `z value`,
    p_value = `Pr(>|z|)`
  ) %>%
  arrange(p_value)

print(logistic_coef)
write_csv(logistic_coef, file.path(output_dir, "logistic_regression_coefficients.csv"))

cat("Classification analysis complete. Results saved in output/.\n")
