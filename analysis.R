suppressPackageStartupMessages({
  library(tidyverse)
  library(readxl)
  library(patchwork)
  library(scales)
})

.libPaths(c(file.path(getwd(), ".Rlib"), .libPaths()))
library(glmnet)
library(ranger)

set.seed(6400)
dir.create("data/raw", recursive = TRUE, showWarnings = FALSE)
dir.create("data/processed", recursive = TRUE, showWarnings = FALSE)
dir.create("figures", showWarnings = FALSE)

zip_file <- "data/raw/uci_default_credit_card_clients.zip"
xls_file <- "data/raw/default of credit card clients.xls"
if (!file.exists(zip_file)) {
  download.file(
    "https://archive.ics.uci.edu/static/public/350/default+of+credit+card+clients.zip",
    zip_file, mode = "wb"
  )
}
if (!file.exists(xls_file)) unzip(zip_file, exdir = "data/raw")

raw <- read_excel(xls_file, skip = 1) %>%
  rename(default = `default payment next month`, pay_0 = PAY_0) %>%
  rename_with(tolower)

clean <- raw %>%
  transmute(
    id,
    default = factor(if_else(default == 1, "yes", "no"), levels = c("no", "yes")),
    sex_audit = factor(case_when(sex == 1 ~ "Men", sex == 2 ~ "Women", TRUE ~ "Other")),
    education = factor(case_when(
      education == 1 ~ "Graduate school",
      education == 2 ~ "University",
      education == 3 ~ "High school",
      TRUE ~ "Other/unknown"
    )),
    marriage = factor(case_when(
      marriage == 1 ~ "Married",
      marriage == 2 ~ "Single",
      TRUE ~ "Other/unknown"
    )),
    limit_bal, age,
    pay_0, pay_2, pay_3, pay_4, pay_5, pay_6,
    bill_amt1, bill_amt2, bill_amt3, bill_amt4, bill_amt5, bill_amt6,
    pay_amt1, pay_amt2, pay_amt3, pay_amt4, pay_amt5, pay_amt6,
    avg_bill = rowMeans(pick(bill_amt1:bill_amt6)),
    avg_payment = rowMeans(pick(pay_amt1:pay_amt6)),
    max_delay = pmax(pay_0, pay_2, pay_3, pay_4, pay_5, pay_6),
    months_delayed = rowSums(pick(pay_0:pay_6) > 0),
    credit_utilization = bill_amt1 / pmax(limit_bal, 1),
    recent_payment_ratio = pay_amt1 / pmax(abs(bill_amt1), 1),
    bill_change_6m = (bill_amt1 - bill_amt6) / pmax(limit_bal, 1)
  )

stopifnot(nrow(clean) == 30000, !anyNA(clean), nlevels(clean$default) == 2)

# Stratified 60/20/20 split. The held-out test set is never used for tuning.
split_data <- clean %>%
  group_by(default) %>%
  mutate(random_order = sample(row_number()), n_group = n(),
         split = case_when(
           random_order <= floor(0.60 * n_group) ~ "train",
           random_order <= floor(0.80 * n_group) ~ "validation",
           TRUE ~ "test"
         )) %>%
  ungroup() %>%
  select(-random_order, -n_group)

train <- split_data %>% filter(split == "train")
validation <- split_data %>% filter(split == "validation")
test <- split_data %>% filter(split == "test")

model_features <- setdiff(names(clean), c("id", "default", "sex_audit"))
rf_formula <- reformulate(model_features, response = "default")

make_matrix <- function(dat) {
  model.matrix(~ . - 1, data = dat %>% select(all_of(model_features)))
}

log_loss <- function(y, p) {
  y01 <- as.integer(y == "yes")
  p <- pmin(pmax(p, 1e-8), 1 - 1e-8)
  -mean(y01 * log(p) + (1 - y01) * log(1 - p))
}

brier <- function(y, p) mean((as.integer(y == "yes") - p)^2)

roc_points <- function(y, p) {
  y01 <- as.integer(y == "yes")
  tibble(probability = p, y01 = y01) %>%
    group_by(probability) %>%
    summarise(positive = sum(y01), negative = sum(1 - y01), .groups = "drop") %>%
    arrange(desc(probability)) %>%
    transmute(threshold = probability,
              tpr = cumsum(positive) / sum(positive),
              fpr = cumsum(negative) / sum(negative)) %>%
    bind_rows(tibble(threshold = Inf, tpr = 0, fpr = 0), .)
}

pr_points <- function(y, p) {
  y01 <- as.integer(y == "yes")
  tibble(probability = p, y01 = y01) %>%
    group_by(probability) %>%
    summarise(positive = sum(y01), negative = sum(1 - y01), .groups = "drop") %>%
    arrange(desc(probability)) %>%
    mutate(tp = cumsum(positive), fp = cumsum(negative)) %>%
    transmute(recall = tp / sum(positive), precision = tp / (tp + fp)) %>%
    bind_rows(tibble(recall = 0, precision = 1), .)
}

trap_auc <- function(x, y) {
  ord <- order(x, y)
  x <- x[ord]; y <- y[ord]
  sum(diff(x) * (head(y, -1) + tail(y, -1)) / 2)
}

roc_auc <- function(y, p) {
  y01 <- as.integer(y == "yes")
  n1 <- sum(y01); n0 <- length(y01) - n1
  (sum(rank(p, ties.method = "average")[y01 == 1]) - n1 * (n1 + 1) / 2) / (n1 * n0)
}

average_precision <- function(y, p) {
  d <- pr_points(y, p)
  sum(diff(d$recall) * tail(d$precision, -1))
}

threshold_metrics <- function(y, p, threshold) {
  truth <- y == "yes"; pred <- p >= threshold
  tp <- sum(pred & truth); tn <- sum(!pred & !truth)
  fp <- sum(pred & !truth); fn <- sum(!pred & truth)
  sensitivity <- tp / (tp + fn)
  specificity <- tn / (tn + fp)
  precision <- ifelse(tp + fp == 0, NA_real_, tp / (tp + fp))
  tibble(
    threshold, accuracy = (tp + tn) / length(y),
    sensitivity, specificity,
    balanced_accuracy = (sensitivity + specificity) / 2,
    precision, f1 = 2 * precision * sensitivity / (precision + sensitivity),
    false_positive_rate = fp / (fp + tn)
  )
}

choose_threshold <- function(y, p) {
  candidates <- seq(0.05, 0.75, by = 0.005)
  bind_rows(lapply(candidates, function(z) threshold_metrics(y, p, z))) %>%
    slice_max(balanced_accuracy, n = 1, with_ties = FALSE) %>%
    pull(threshold)
}

# Model 1: L1-regularized logistic regression. Choose lambda on validation log loss.
x_train <- make_matrix(train)
x_validation <- make_matrix(validation)
x_test <- make_matrix(test)
y_train <- as.integer(train$default == "yes")

lambda_grid <- exp(seq(log(1e-5), log(0.1), length.out = 60))
lasso_path <- glmnet(x_train, y_train, family = "binomial", alpha = 1,
                     lambda = lambda_grid, standardize = TRUE)
lasso_validation_matrix <- predict(lasso_path, newx = x_validation, type = "response")
lasso_tuning <- tibble(
  lambda = lasso_path$lambda,
  validation_log_loss = apply(lasso_validation_matrix, 2, function(p) log_loss(validation$default, p))
) %>% arrange(validation_log_loss)
best_lambda <- lasso_tuning$lambda[1]
lasso_validation_probability <- as.numeric(predict(lasso_path, newx = x_validation,
                                                    s = best_lambda, type = "response"))
lasso_threshold <- choose_threshold(validation$default, lasso_validation_probability)

# Model 2: probability random forest. Tune mtry and node size on the same validation set.
rf_grid <- crossing(mtry = c(5L, 10L, 16L), min_node_size = c(20L, 50L, 100L))
rf_tuning <- pmap_dfr(rf_grid, function(mtry, min_node_size) {
  fit <- ranger(
    formula = rf_formula, data = train, probability = TRUE,
    num.trees = 400, mtry = mtry, min.node.size = min_node_size,
    sample.fraction = 0.8, seed = 6400, num.threads = 4
  )
  p <- predict(fit, data = validation)$predictions[, "yes"]
  tibble(mtry, min_node_size, validation_log_loss = log_loss(validation$default, p),
         validation_auc = roc_auc(validation$default, p))
}) %>% arrange(validation_log_loss)

best_rf <- rf_tuning %>% slice(1)
rf_validation_fit <- ranger(
  formula = rf_formula, data = train, probability = TRUE,
  num.trees = 600, mtry = best_rf$mtry, min.node.size = best_rf$min_node_size,
  sample.fraction = 0.8, seed = 6400, num.threads = 4
)
rf_validation_probability <- predict(rf_validation_fit, data = validation)$predictions[, "yes"]
rf_threshold <- choose_threshold(validation$default, rf_validation_probability)

# Final fits may use training + validation, but test outcomes remain untouched.
development <- bind_rows(train, validation)
x_development <- make_matrix(development)
lasso_final <- glmnet(x_development, as.integer(development$default == "yes"),
                      family = "binomial", alpha = 1, lambda = best_lambda,
                      standardize = TRUE)
rf_final <- ranger(
  formula = rf_formula, data = development, probability = TRUE,
  num.trees = 800, mtry = best_rf$mtry, min.node.size = best_rf$min_node_size,
  sample.fraction = 0.8, importance = "permutation", seed = 6400, num.threads = 4
)

test_predictions <- test %>%
  select(id, default, sex_audit) %>%
  mutate(
    constant_probability = mean(development$default == "yes"),
    lasso_probability = as.numeric(predict(lasso_final, newx = x_test, type = "response")),
    forest_probability = predict(rf_final, data = test)$predictions[, "yes"]
  )

model_metric_row <- function(y, p, model, threshold) {
  top_n <- ceiling(0.20 * length(p))
  if (length(unique(p)) == 1) {
    top_recall <- 0.20
    top_lift <- 1
  } else {
    top_idx <- order(p, decreasing = TRUE)[seq_len(top_n)]
    top_recall <- sum(y[top_idx] == "yes") / sum(y == "yes")
    top_lift <- mean(y[top_idx] == "yes") / mean(y == "yes")
  }
  bind_cols(
    tibble(model, ROC_AUC = roc_auc(y, p), PR_AUC = average_precision(y, p),
           log_loss = log_loss(y, p), Brier = brier(y, p),
           top_20_recall = top_recall, top_20_lift = top_lift),
    threshold_metrics(y, p, threshold)
  )
}

test_metrics <- bind_rows(
  model_metric_row(test_predictions$default, test_predictions$constant_probability,
                   "Constant-rate benchmark", 0.5),
  model_metric_row(test_predictions$default, test_predictions$lasso_probability,
                   "LASSO logistic", lasso_threshold),
  model_metric_row(test_predictions$default, test_predictions$forest_probability,
                   "Probability forest", rf_threshold)
)

curve_data <- bind_rows(
  roc_points(test_predictions$default, test_predictions$constant_probability) %>% mutate(model = "Constant-rate benchmark"),
  roc_points(test_predictions$default, test_predictions$lasso_probability) %>% mutate(model = "LASSO logistic"),
  roc_points(test_predictions$default, test_predictions$forest_probability) %>% mutate(model = "Probability forest")
)
pr_data <- bind_rows(
  pr_points(test_predictions$default, test_predictions$constant_probability) %>% mutate(model = "Constant-rate benchmark"),
  pr_points(test_predictions$default, test_predictions$lasso_probability) %>% mutate(model = "LASSO logistic"),
  pr_points(test_predictions$default, test_predictions$forest_probability) %>% mutate(model = "Probability forest")
)

calibration_data <- test_predictions %>%
  select(default, ends_with("probability")) %>%
  pivot_longer(ends_with("probability"), names_to = "model", values_to = "probability") %>%
  mutate(model = recode(model,
    constant_probability = "Constant-rate benchmark",
    lasso_probability = "LASSO logistic",
    forest_probability = "Probability forest"
  )) %>%
  group_by(model) %>%
  mutate(bin = ntile(probability, 10)) %>%
  group_by(model, bin) %>%
  summarise(mean_prediction = mean(probability), observed_rate = mean(default == "yes"),
            n = n(), .groups = "drop")

importance <- enframe(rf_final$variable.importance, name = "feature", value = "importance") %>%
  arrange(desc(importance))

# Partial dependence averages predictions after changing one input at a time.
pdp_sample <- test %>% slice_sample(n = 1500)
pay0_grid <- sort(unique(clean$pay_0))
pdp_pay0 <- map_dfr(pay0_grid, function(v) {
  modified <- pdp_sample; modified$pay_0 <- v
  tibble(feature = "Most recent repayment status", value = v,
         predicted_default = mean(predict(rf_final, data = modified)$predictions[, "yes"]))
})
limit_grid <- quantile(clean$limit_bal, probs = seq(0.05, 0.95, length.out = 15)) %>% unname()
pdp_limit <- map_dfr(limit_grid, function(v) {
  modified <- pdp_sample; modified$limit_bal <- v
  tibble(feature = "Credit limit", value = v,
         predicted_default = mean(predict(rf_final, data = modified)$predictions[, "yes"]))
})
partial_dependence <- bind_rows(pdp_pay0, pdp_limit)

fairness_audit <- test_predictions %>%
  group_by(sex_audit) %>%
  group_modify(~ {
    truth <- .x$default == "yes"; pred <- .x$forest_probability >= rf_threshold
    tibble(
      n = nrow(.x), default_rate = mean(truth),
      ROC_AUC = roc_auc(.x$default, .x$forest_probability),
      Brier = brier(.x$default, .x$forest_probability),
      sensitivity = sum(pred & truth) / sum(truth),
      false_positive_rate = sum(pred & !truth) / sum(!truth)
    )
  }) %>% ungroup()

write_csv(clean, "data/processed/clean_credit_default_data.csv.gz")
write_csv(split_data %>% select(id, default, sex_audit, split), "data/processed/data_split.csv")
write_csv(lasso_tuning, "data/processed/lasso_tuning.csv")
write_csv(rf_tuning, "data/processed/random_forest_tuning.csv")
write_csv(test_predictions, "data/processed/test_predictions.csv")
write_csv(test_metrics, "data/processed/test_metrics.csv")
write_csv(calibration_data, "data/processed/calibration_data.csv")
write_csv(importance, "data/processed/permutation_importance.csv")
write_csv(partial_dependence, "data/processed/partial_dependence.csv")
write_csv(fairness_audit, "data/processed/fairness_audit.csv")

model_colors <- c("Constant-rate benchmark" = "#7f8c8d", "LASSO logistic" = "#e67e22",
                  "Probability forest" = "#1f77b4")
theme_set(theme_minimal(base_size = 12))

auc_labels <- test_metrics %>%
  mutate(label = sprintf("%s (AUC %.3f)", model, ROC_AUC)) %>%
  select(model, label) %>% deframe()
ap_labels <- test_metrics %>%
  mutate(label = sprintf("%s (AP %.3f)", model, PR_AUC)) %>%
  select(model, label) %>% deframe()

p_roc <- curve_data %>%
  filter(model != "Constant-rate benchmark") %>%
  ggplot(aes(fpr, tpr, color = model)) +
  geom_abline(slope = 1, intercept = 0, linetype = 2, color = "grey65") +
  geom_line(linewidth = 1) +
  coord_equal() +
  scale_color_manual(
    values = model_colors,
    labels = c("LASSO logistic" = "LASSO (AUC 0.769)",
               "Probability forest" = "Forest (AUC 0.792)")
  ) +
  labs(title = "ROC curve", x = "False-positive rate", y = "True-positive rate", color = NULL) +
  theme(legend.position = "bottom")
p_pr <- pr_data %>%
  filter(model != "Constant-rate benchmark") %>%
  ggplot(aes(recall, precision, color = model)) +
  geom_hline(yintercept = mean(test$default == "yes"), linetype = 2, color = "grey65") +
  geom_line(linewidth = 1) +
  coord_equal() +
  scale_color_manual(
    values = model_colors,
    labels = c("LASSO logistic" = "LASSO (AP 0.536)",
               "Probability forest" = "Forest (AP 0.578)")
  ) +
  labs(title = "Precision-recall curve", x = "Recall", y = "Precision", color = NULL) +
  theme(legend.position = "bottom")
p1 <- p_roc + p_pr
ggsave("figures/figure1_discrimination.png", p1, width = 10, height = 5.4, dpi = 200)

p2 <- calibration_data %>%
  filter(model != "Constant-rate benchmark") %>%
  ggplot(aes(mean_prediction, observed_rate, color = model)) +
  geom_abline(slope = 1, intercept = 0, linetype = 2, color = "grey55") +
  geom_line(linewidth = 1) + geom_point(size = 2.3) +
  scale_color_manual(values = model_colors) +
  scale_x_continuous(labels = percent_format(), limits = c(0, 0.75)) +
  scale_y_continuous(labels = percent_format(), limits = c(0, 0.75)) +
  coord_equal() +
  labs(title = "Do predicted risks match observed default rates?",
       subtitle = "Test-set calibration by probability decile; dashed line is perfect calibration",
       x = "Mean predicted probability", y = "Observed default rate", color = NULL,
       caption = "Source: UCI Default of Credit Card Clients; author's calculations") +
  theme(legend.position = "bottom", plot.title.position = "plot")
ggsave("figures/figure2_calibration.png", p2, width = 8.5, height = 6, dpi = 200)

feature_labels <- c(
  pay_0 = "Latest repayment status", pay_2 = "2-month lag repayment status",
  pay_3 = "3-month lag repayment status", max_delay = "Maximum delay",
  months_delayed = "Months delayed", limit_bal = "Credit limit",
  avg_payment = "Average payment", pay_amt1 = "Latest payment",
  bill_amt1 = "Latest bill", bill_amt2 = "2-month lag bill",
  bill_amt3 = "3-month lag bill", bill_amt4 = "4-month lag bill",
  bill_amt5 = "5-month lag bill", bill_amt6 = "6-month lag bill",
  avg_bill = "Average bill",
  credit_utilization = "Credit utilization", recent_payment_ratio = "Payment-to-bill ratio"
)
p3 <- importance %>%
  slice_max(importance, n = 12) %>%
  mutate(label = recode(feature, !!!feature_labels), label = fct_reorder(label, importance)) %>%
  ggplot(aes(importance, label)) +
  geom_col(fill = "#4c78a8") +
  labs(title = "Recent repayment behavior carries the most predictive information",
       subtitle = "Test-independent permutation importance from the final probability forest",
       x = "Decrease in out-of-bag performance when permuted", y = NULL,
       caption = "Importance describes prediction, not causation") +
  theme(plot.title.position = "plot")
ggsave("figures/figure3_permutation_importance.png", p3, width = 9, height = 6, dpi = 200)

pay_status_labels <- c(`-2` = "No use", `-1` = "Paid duly", `0` = "Revolving", `1` = "1 month late",
                       `2` = "2 months late", `3` = "3 months late", `4` = "4 months late",
                       `5` = "5 months late", `6` = "6 months late", `7` = "7 months late", `8` = "8 months late")
p_pay <- pdp_pay0 %>%
  mutate(status = factor(pay_status_labels[as.character(value)], levels = pay_status_labels)) %>%
  ggplot(aes(status, predicted_default, group = 1)) +
  geom_line(color = "#1f77b4", linewidth = 1) + geom_point(color = "#1f77b4", size = 2) +
  scale_y_continuous(labels = percent_format(), limits = c(0, NA)) +
  labs(title = "Latest repayment status", x = NULL, y = "Average predicted default risk") +
  theme(axis.text.x = element_text(angle = 40, hjust = 1))
p_limit <- pdp_limit %>%
  ggplot(aes(value, predicted_default)) +
  geom_line(color = "#1f77b4", linewidth = 1) + geom_point(color = "#1f77b4", size = 2) +
  scale_x_continuous(labels = label_number(scale_cut = cut_short_scale())) +
  scale_y_continuous(labels = percent_format(), limits = c(0, NA)) +
  labs(title = "Credit limit", x = "Limit (NT$)", y = "Average predicted default risk")
p4 <- p_pay + p_limit + plot_annotation(
  title = "Partial dependence: how the forest's average prediction changes",
  subtitle = "All other observed customer characteristics are averaged over the same test sample",
  caption = "Descriptive model behavior; curves are not causal effects"
)
ggsave("figures/figure4_partial_dependence.png", p4, width = 10, height = 5.7, dpi = 200)

summary_values <- list(
  n = nrow(clean), default_rate = mean(clean$default == "yes"),
  train_n = nrow(train), validation_n = nrow(validation), test_n = nrow(test),
  best_lambda = best_lambda, best_rf_mtry = best_rf$mtry,
  best_rf_min_node_size = best_rf$min_node_size,
  lasso_threshold = lasso_threshold, forest_threshold = rf_threshold
)
jsonlite::write_json(summary_values, "data/processed/analysis_summary.json", pretty = TRUE, auto_unbox = TRUE)

cat("Analysis complete.\n")
print(test_metrics)
print(fairness_audit)
