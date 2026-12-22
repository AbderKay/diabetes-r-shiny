# Pipeline complet : données -> EDA -> comparaison -> tuning -> test
# À lancer depuis la racine du projet : source("train_model.R")
# Les marqueurs "## ---- nom ----" permettent au rapport Rmd de réutiliser
# exactement ce code (knitr::read_chunk) sans le dupliquer.

## ---- packages ----
library(tidymodels)
library(ggplot2)
source("R/helpers.R", encoding = "UTF-8")

SEED <- 2026
set.seed(SEED)
theme_set(theme_minimal(base_size = 11))
dir.create("models", showWarnings = FALSE)

## ---- load ----
source("data/01_load_dataset.R")
diabetes_df <- check_and_prepare(SynthDiabetes2)
stopifnot(nrow(diabetes_df) == 768, ncol(diabetes_df) == 9)
write.csv(diabetes_df, "data/SynthDiabetes2_used.csv", row.names = FALSE, na = "")

## ---- audit ----
audit <- tibble(
  variable    = names(diabetes_df),
  classe      = sapply(diabetes_df, function(x) class(x)[1]),
  manquants   = sapply(diabetes_df, function(x) sum(is.na(x))),
  pct_manquants = round(100 * manquants / nrow(diabetes_df), 1)
)
write.csv(audit, "models/data_dictionary_audit.csv", row.names = FALSE)

## ---- descriptive ----
long_df <- diabetes_df |>
  pivot_longer(all_of(PREDICTORS), names_to = "variable", values_to = "valeur")

desc_by_class <- long_df |>
  filter(!is.na(valeur)) |>
  group_by(variable, diabetes) |>
  summarise(n = n(), moyenne = mean(valeur), ecart_type = sd(valeur),
            mediane = median(valeur), .groups = "drop")
write.csv(desc_by_class, "models/descriptive_summary_by_class.csv", row.names = FALSE)

## ---- plot-outcome ----
p_outcome <- diabetes_df |>
  count(diabetes) |>
  mutate(pct = n / sum(n)) |>
  ggplot(aes(diabetes, n, fill = diabetes)) +
  geom_col(width = 0.55, show.legend = FALSE) +
  geom_text(aes(label = paste0(n, " (", percent(pct, 0.1), ")")), vjust = -0.4) +
  scale_fill_manual(values = CLASS_COLORS) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.12))) +
  labs(title = "Répartition de la variable cible", x = NULL, y = "Observations")
ggsave("models/eda_outcome_distribution.png", p_outcome, width = 6, height = 4, dpi = 150, bg = "white")
p_outcome

## ---- plot-missing ----
p_missing <- ggplot(audit, aes(pct_manquants, reorder(variable, pct_manquants))) +
  geom_col(fill = "#2a78d6", width = 0.6) +
  geom_text(aes(label = paste0(pct_manquants, " %")), hjust = -0.15, size = 3.3) +
  scale_x_continuous(expand = expansion(mult = c(0, 0.15))) +
  labs(title = "Valeurs manquantes par variable", x = "% manquant", y = NULL)
ggsave("models/eda_missingness.png", p_missing, width = 6, height = 4, dpi = 150, bg = "white")
p_missing

## ---- plot-predictors ----
p_predictors <- long_df |>
  filter(!is.na(valeur)) |>
  ggplot(aes(diabetes, valeur, fill = diabetes)) +
  geom_boxplot(outlier.size = 0.6, alpha = 0.8, show.legend = FALSE) +
  facet_wrap(~variable, scales = "free_y", ncol = 4) +
  scale_fill_manual(values = CLASS_COLORS) +
  labs(title = "Distribution des prédicteurs selon la classe", x = NULL, y = NULL)
ggsave("models/eda_predictor_distributions.png", p_predictors, width = 9, height = 5, dpi = 150, bg = "white")
p_predictors

## ---- split ----
set.seed(SEED)
data_split <- initial_split(diabetes_df, prop = 0.80, strata = diabetes)
train_df <- training(data_split)
test_df  <- testing(data_split)

set.seed(SEED)
folds <- vfold_cv(train_df, v = 5, strata = diabetes)

## ---- recipe ----
diab_recipe <- recipe(diabetes ~ ., data = train_df) |>
  step_impute_median(all_numeric_predictors()) |>
  step_zv(all_predictors()) |>
  step_normalize(all_numeric_predictors())

## ---- models ----
baseline_specs <- list(
  "Logistic Regression" = logistic_reg() |> set_engine("glm"),
  "Decision Tree" = decision_tree(mode = "classification") |> set_engine("rpart"),
  "Random Forest" = rand_forest(mode = "classification", trees = 500) |>
    set_engine("ranger", seed = SEED),
  "SVM-RBF" = svm_rbf(mode = "classification") |> set_engine("kernlab"),
  "XGBoost" = boost_tree(mode = "classification", trees = 300, learn_rate = 0.05) |>
    set_engine("xgboost", nthread = 1)
)
make_workflow <- function(spec) {
  workflow() |> add_recipe(diab_recipe) |> add_model(spec)
}

## ---- baseline-cv ----
cv_metrics <- metric_set(roc_auc, pr_auc, accuracy, sensitivity, specificity, brier_class)
cv_control <- control_resamples(save_pred = TRUE)

baseline_res <- lapply(baseline_specs, function(spec) {
  set.seed(SEED)
  fit_resamples(make_workflow(spec), folds, metrics = cv_metrics, control = cv_control)
})
cv_comparison <- bind_rows(lapply(baseline_res, collect_metrics), .id = "modele") |>
  select(modele, .metric, mean, std_err)
write.csv(cv_comparison, "models/cv_model_comparison.csv", row.names = FALSE)

## ---- tuning ----
rf_wf <- make_workflow(
  rand_forest(mode = "classification", trees = 500, mtry = tune(), min_n = tune()) |>
    set_engine("ranger", seed = SEED))
xgb_wf <- make_workflow(
  boost_tree(mode = "classification", trees = tune(), tree_depth = tune(),
             learn_rate = tune(), min_n = tune()) |>
    set_engine("xgboost", nthread = 1))

rf_grid <- grid_regular(mtry(c(1L, 6L)), min_n(c(5L, 40L)), levels = c(4, 4))
set.seed(SEED)
xgb_grid <- grid_space_filling(
  trees(c(50L, 500L)), tree_depth(c(1L, 6L)),
  learn_rate(c(-2.5, -0.7)), min_n(c(2L, 30L)), size = 20)

tune_control <- control_grid(save_pred = TRUE)
set.seed(SEED)
rf_tuned  <- tune_grid(rf_wf,  folds, grid = rf_grid,  metrics = cv_metrics, control = tune_control)
set.seed(SEED)
xgb_tuned <- tune_grid(xgb_wf, folds, grid = xgb_grid, metrics = cv_metrics, control = tune_control)

best_rf  <- select_best(rf_tuned,  metric = "roc_auc")
best_xgb <- select_best(xgb_tuned, metric = "roc_auc")
tuned_cv <- bind_rows(
  "Random Forest (tuned)" = collect_metrics(rf_tuned),
  "XGBoost (tuned)"       = collect_metrics(xgb_tuned), .id = "modele")
write.csv(tuned_cv, "models/tuned_cv_metrics.csv", row.names = FALSE)

## ---- ranking ----
tuned_best <- bind_rows(
  "Random Forest (tuned)" = show_best(rf_tuned,  metric = "roc_auc", n = 1),
  "XGBoost (tuned)"       = show_best(xgb_tuned, metric = "roc_auc", n = 1), .id = "modele")

ranking <- cv_comparison |>
  filter(.metric == "roc_auc") |>
  bind_rows(tuned_best) |>
  select(modele, roc_auc_cv = mean, erreur_std = std_err) |>
  arrange(desc(roc_auc_cv)) |>
  mutate(rang = row_number(), .before = 1)
write.csv(ranking, "models/candidate_ranking.csv", row.names = FALSE)
best_name <- ranking$modele[1]

## ---- final-fit ----
final_wf <- switch(best_name,
  "Random Forest (tuned)" = finalize_workflow(rf_wf, best_rf),
  "XGBoost (tuned)"       = finalize_workflow(xgb_wf, best_xgb),
  make_workflow(baseline_specs[[best_name]]))
set.seed(SEED)
final_fit <- fit(final_wf, data = train_df)

## ---- test-eval ----
test_pred <- predict(final_fit, test_df, type = "prob") |>
  transmute(diabetes = test_df$diabetes, .pred_pos, .pred_neg,
            .pred_class = factor(if_else(.pred_pos >= 0.5, "pos", "neg"),
                                 levels = c("pos", "neg")))

test_metrics <- bind_rows(
  roc_auc(test_pred, diabetes, .pred_pos),
  pr_auc(test_pred, diabetes, .pred_pos),
  accuracy(test_pred, diabetes, .pred_class),
  sensitivity(test_pred, diabetes, .pred_class),
  specificity(test_pred, diabetes, .pred_class),
  precision(test_pred, diabetes, .pred_class),
  f_meas(test_pred, diabetes, .pred_class),
  brier_class(test_pred, diabetes, .pred_pos)
) |> select(metrique = .metric, valeur = .estimate)

conf_mat_df <- as.data.frame(table(prediction = test_pred$.pred_class,
                                   verite = test_pred$diabetes))
auc_ci <- as.numeric(pROC::ci.auc(test_pred$diabetes, test_pred$.pred_pos,
                                  levels = c("neg", "pos"), direction = "<"))

write.csv(test_metrics, "models/test_metrics.csv", row.names = FALSE)
write.csv(conf_mat_df, "models/confusion_matrix.csv", row.names = FALSE)
write.csv(test_pred, "models/test_predictions.csv", row.names = FALSE)

## ---- plot-roc ----
p_roc <- roc_curve(test_pred, diabetes, .pred_pos) |>
  ggplot(aes(1 - specificity, sensitivity)) +
  geom_abline(linetype = "dashed", colour = "grey60") +
  geom_path(colour = "#2a78d6", linewidth = 1) +
  coord_equal() +
  labs(title = "Courbe ROC sur le jeu de test",
       subtitle = sprintf("%s, AUC = %.3f", best_name, test_metrics$valeur[1]),
       x = "1 - spécificité", y = "Sensibilité")
ggsave("models/test_roc_curve.png", p_roc, width = 5, height = 5, dpi = 150, bg = "white")
p_roc

## ---- threshold ----
# Prédictions hors-pli du modèle retenu : le jeu de test n'intervient pas ici
oof_pred <- switch(best_name,
  "Random Forest (tuned)" = collect_predictions(rf_tuned, parameters = best_rf),
  "XGBoost (tuned)"       = collect_predictions(xgb_tuned, parameters = best_xgb),
  collect_predictions(baseline_res[[best_name]]))
thresholds <- seq(0.2, 0.6, by = 0.1)
threshold_table <- bind_cols(seuil = thresholds, bind_rows(lapply(thresholds, function(s)
  metrics_at_threshold(oof_pred$diabetes, oof_pred$.pred_pos, s))))

## ---- importance ----
# Importance par permutation : baisse d'AUC quand une variable est mélangée
auc_of <- function(d) roc_auc_vec(d$diabetes, predict(final_fit, d, type = "prob")$.pred_pos)
auc_ref <- auc_of(train_df)
set.seed(SEED)
importance_df <- tibble(variable = PREDICTORS, baisse_auc = sapply(PREDICTORS, function(v) {
  mean(replicate(20, { d <- train_df; d[[v]] <- sample(d[[v]]); auc_ref - auc_of(d) }))
})) |> arrange(desc(baisse_auc))
p_importance <- ggplot(importance_df, aes(baisse_auc, reorder(variable, baisse_auc))) +
  geom_col(fill = "#2a78d6", width = 0.6) +
  labs(title = "Importance des variables par permutation",
       x = "Baisse moyenne de ROC-AUC (entraînement)", y = NULL)
p_importance

## ---- save ----
saveRDS(final_fit, "models/final_workflow.rds")
writeLines(best_name, "models/selected_model.txt")
writeLines(capture.output(sessionInfo()), "models/sessionInfo.txt")
