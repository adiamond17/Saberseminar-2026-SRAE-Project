# ***Run this file third***


# -------------------------------------------------------
# STEP 3A: building model data and split
# -------------------------------------------------------

model_data <- sio_outcomes %>%
  select(
    game_pk, inning, inning_topbot, game_year,
    any_baserunner, any_run_scored,
    mean_woba_allowed,
    mean_xwoba, max_xwoba, park_factor,
    fielding_run_diff, li_tango,
    pitcher_days_rest, platoon_adv_pct
  ) %>%
  mutate(
    # ensuring that the 30 day rest cap is applied in model data as well
    pitcher_days_rest = pmin(pitcher_days_rest, 30)
  )

train_data <- model_data %>% filter(game_year %in% c(2023, 2024))
test_data  <- model_data %>% filter(game_year == 2025)

cat("Training observations (2023-2024):", nrow(train_data), "\n")
cat("Test observations (2025):", nrow(test_data), "\n")
cat("Pitcher days rest summary in model data:\n")
print(summary(model_data$pitcher_days_rest))
cat("Max pitcher days rest:", max(model_data$pitcher_days_rest), "\n")


# -------------------------------------------------------
# STEP 3B: defining regression recipe and model specification &
# predicting mean_woba_allowed as continuous outcome
# -------------------------------------------------------

xgb_recipe <- recipe(mean_woba_allowed ~ mean_xwoba + max_xwoba +
                       park_factor + fielding_run_diff +
                       li_tango + inning + pitcher_days_rest +
                       platoon_adv_pct,
                     data = train_data) %>%
  step_normalize(all_numeric_predictors())

xgb_spec <- boost_tree(
  trees          = tune(),
  tree_depth     = tune(),
  learn_rate     = tune(),
  min_n          = tune(),
  sample_size    = tune(),
  loss_reduction = tune()
) %>%
  set_engine("xgboost") %>%
  set_mode("regression")

xgb_workflow <- workflow() %>%
  add_recipe(xgb_recipe) %>%
  add_model(xgb_spec)


# -------------------------------------------------------
# STEP 3C: cross validation and tuning
# -------------------------------------------------------

set.seed(42)
cv_folds <- vfold_cv(train_data, v = 5, repeats = 2)

xgb_grid <- grid_space_filling(
  trees(range = c(100, 800)),
  tree_depth(range = c(2, 6)),
  learn_rate(range = c(-3, -1)),
  min_n(range = c(5, 25)),
  sample_size = sample_prop(range = c(0.6, 0.9)),
  loss_reduction(range = c(-5, 0)),
  size = 30
)

cat("\nTuning XGBoost regression - this may take a few minutes...\n")

xgb_tune <- tune_grid(
  xgb_workflow,
  resamples = cv_folds,
  grid      = xgb_grid,
  metrics   = metric_set(rmse, rsq),
  control   = control_grid(save_pred = TRUE, verbose = TRUE)
)


# -------------------------------------------------------
# STEP 3D: selecting best model and fit
# -------------------------------------------------------

cat("\nTop 5 hyperparameter combinations by RMSE:\n")
print(show_best(xgb_tune, metric = "rmse", n = 5))

best_params <- select_best(xgb_tune, metric = "rmse")

xgb_final <- xgb_workflow %>%
  finalize_workflow(best_params)

xgb_fit <- xgb_final %>%
  fit(data = train_data)


# -------------------------------------------------------
# STEP 3E: evaluating on 2025 test data
# -------------------------------------------------------

test_preds <- xgb_fit %>%
  predict(test_data) %>%
  bind_cols(test_data %>% select(mean_woba_allowed, game_pk,
                                 inning, inning_topbot))

cat("\nTest set evaluation (2025):\n")

rmse_result <- test_preds %>%
  rmse(truth = mean_woba_allowed, estimate = .pred)
print(rmse_result)

rsq_result <- test_preds %>%
  rsq(truth = mean_woba_allowed, estimate = .pred)
print(rsq_result)

# predicted vs actual by decile
cal_check <- test_preds %>%
  mutate(decile = ntile(.pred, 10)) %>%
  group_by(decile) %>%
  summarise(
    mean_predicted = round(mean(.pred), 3),
    actual_mean    = round(mean(mean_woba_allowed), 3),
    n              = n(),
    .groups        = "drop"
  )

cat("\nPredicted vs actual mean wOBA by decile:\n")
print(cal_check)


# -------------------------------------------------------
# STEP 3F: adding threat scores to sio_outcomes
# -------------------------------------------------------

threat_preds <- xgb_fit %>%
  predict(model_data) %>%
  bind_cols(model_data)

sio_outcomes <- threat_preds %>%
  rename(threat_score = .pred)

cat("\nThreat score summary:\n")
print(summary(sio_outcomes$threat_score))


# -------------------------------------------------------
# STEP 3G: variable importance
# -------------------------------------------------------

cat("\nVariable importance:\n")
xgb_fit %>%
  extract_fit_parsnip() %>%
  vip::vi() %>%
  print()


# -------------------------------------------------------
# STEP 3H: XGBoost model assumption checks &
# feature importance stability and overfitting check
# -------------------------------------------------------

# feature importance stability across seeds
cat("Feature importance stability across seeds:\n")
set.seed_list <- c(42, 123, 456, 789, 1000)

importance_list <- map_dfr(set.seed_list, function(s) {
  set.seed(s)
  
  xgb_fit_temp <- xgb_final %>%
    fit(data = train_data)
  
  xgb_fit_temp %>%
    extract_fit_parsnip() %>%
    vip::vi() %>%
    mutate(seed = s)
})

importance_list %>%
  group_by(Variable) %>%
  summarise(
    mean_importance = round(mean(Importance), 4),
    sd_importance   = round(sd(Importance), 4),
    cv              = round(sd(Importance) / mean(Importance), 3)
  ) %>%
  arrange(desc(mean_importance)) %>%
  print()

# overfitting check - train vs holdout RMSE
cat("\nOverfitting check — train vs holdout RMSE:\n")
train_preds <- xgb_fit %>%
  predict(train_data) %>%
  bind_cols(train_data %>% select(mean_woba_allowed))

train_rmse <- train_preds %>%
  rmse(truth = mean_woba_allowed, estimate = .pred)

cat("Training RMSE:", round(train_rmse$.estimate, 4), "\n")
cat("Holdout RMSE (2025):", "\n")
print(rmse_result)
cat("Gap (holdout - train):",
    round(rmse_result$.estimate - train_rmse$.estimate, 4), "\n")
cat("Interpretation: gap < 0.05 suggests minimal overfitting\n")

