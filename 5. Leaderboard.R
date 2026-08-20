# ***Run this file fifth***


# -------------------------------------------------------
# STEP 5A: adding is_shutdown outcome & removing walk-offs since I only want 
# observations where pitchers had opportunity to complete inning
# Only 19 walk-offs that were removed
# -------------------------------------------------------

sio_outcomes <- model_data %>%
  left_join(
    threat_preds %>%
      select(game_pk, inning, inning_topbot, threat_score = .pred),
    by = c("game_pk", "inning", "inning_topbot")
  ) %>%
  left_join(
    sio_wpa_inning %>%
      select(game_pk, inning, inning_topbot, actual_wpa),
    by = c("game_pk", "inning", "inning_topbot")
  ) %>%
  left_join(
    sio_table %>%
      select(game_pk, inning, inning_topbot,
             pitcher, player_name),
    by = c("game_pk", "inning", "inning_topbot")
  ) %>%
  left_join(
    sio_table %>%
      select(game_pk, inning, inning_topbot,
             inning_start_win_exp),
    by = c("game_pk", "inning", "inning_topbot")
  ) %>%
  anti_join(walkoff_sios,
            by = c("game_pk", "inning", "inning_topbot")) %>%
  filter(actual_wpa <= 0.5) %>%
  mutate(
    pressure_raw      = inning_start_win_exp * (1 - inning_start_win_exp),
    pressure          = pressure_raw / mean(pressure_raw, na.rm = TRUE),
    threat_normalized = threat_score / mean(threat_score, na.rm = TRUE),
    danger            = threat_normalized * pressure,
    is_shutdown       = as.integer(any_baserunner == 0)
  )

cat("SIOs in sio_outcomes:", nrow(sio_outcomes), "\n")
cat("True shutdown rate:", round(mean(sio_outcomes$is_shutdown), 3), "\n")
cat("NAs in is_shutdown:", sum(is.na(sio_outcomes$is_shutdown)), "\n")


# -------------------------------------------------------
# STEP 5B: leave-one-season-out cross-validation
# Fitting on 2 seasons, predicting the 3rd
# -------------------------------------------------------

# fitting on 2024 & 2025, predicting 2023
model_2023 <- glm(
  is_shutdown ~ threat_score + fielding_run_diff +
    li_tango + inning + park_factor + pitcher_days_rest,
  data   = sio_outcomes %>% filter(game_year %in% c(2024, 2025)),
  family = binomial(link = "logit")
)

# fitting on 2023 & 2025, predicting 2024
model_2024 <- glm(
  is_shutdown ~ threat_score + fielding_run_diff +
    li_tango + inning + park_factor + pitcher_days_rest,
  data   = sio_outcomes %>% filter(game_year %in% c(2023, 2025)),
  family = binomial(link = "logit")
)

# fitting on 2023 & 2024, predicting 2025
model_2025 <- glm(
  is_shutdown ~ threat_score + fielding_run_diff +
    li_tango + inning + park_factor + pitcher_days_rest,
  data   = sio_outcomes %>% filter(game_year %in% c(2023, 2024)),
  family = binomial(link = "logit")
)

cat("Three leave-one-season-out models fit\n")
cat("\nModel predicting 2023:\n")
print(summary(model_2023))
cat("\nModel predicting 2024:\n")
print(summary(model_2024))
cat("\nModel predicting 2025:\n")
print(summary(model_2025))


# -------------------------------------------------------
# STEP 5C: Logistic Model Assumption Checks
# -------------------------------------------------------


# 1. Binary Response Assumption

cat("Binary response check:\n")
cat("Unique values of is_shutdown:",
    unique(sio_outcomes$is_shutdown), "\n")
cat("Class:", class(sio_outcomes$is_shutdown), "\n")
cat("NAs:", sum(is.na(sio_outcomes$is_shutdown)), "\n")


# 2. Independence Assumption
# Durbin-Watson test for autocorrelation in residuals

cat("\nIndependence assumption — Durbin-Watson test:\n")
dw_result <- dwtest(model_2025)
print(dw_result)
cat("Interpretation: p > 0.05 suggests no significant autocorrelation\n")


# 3. Multicollinearity check

cat("\nMulticollinearity check — Variance Inflation Factors:\n")
vif_result <- vif(model_2025)
print(round(vif_result, 3))
cat("VIF > 5 concerning, VIF > 10 problematic\n")


# 4. Linearity of log-odds
# Continuous predictors should be linearly related to the log-odds of the outcome

cat("\nLinearity of log-odds check:\n")

# getting training data for model_2025 (2023 & 2024)
train_2025 <- sio_outcomes %>%
  filter(game_year %in% c(2023, 2024))

train_2025 <- train_2025 %>%
  mutate(
    pred_probs = predict(model_2025, newdata = train_2025,
                         type = "response"),
    log_odds   = log(pred_probs / (1 - pred_probs))
  )

# plotting each continuous predictor vs log-odds
continuous_predictors <- c("threat_score", "fielding_run_diff",
                           "li_tango", "inning",
                           "park_factor", "pitcher_days_rest")

linearity_plots <- map(continuous_predictors, function(var) {
  ggplot(train_2025, aes(x = .data[[var]], y = log_odds)) +
    geom_point(alpha = 0.3, color = "#003087", size = 1.5) +
    geom_smooth(method = "loess", color = "#E87722",
                linewidth = 1, se = TRUE) +
    geom_smooth(method = "lm", color = "gray50",
                linewidth = 0.8, linetype = "dashed",
                se = FALSE) +
    labs(
      title    = paste(var, "vs Log-Odds"),
      subtitle = "Orange = loess fit | Dashed = linear fit",
      x        = var,
      y        = "Log-Odds of Shutdown"
    ) +
    theme_bw(base_size = 11) +
    theme(
      plot.title  = element_text(face = "bold", size = 12,
                                 hjust = 0.5),
      plot.subtitle = element_text(size = 9, hjust = 0.5,
                                   color = "gray40")
    )
})

# saving all linearity plots to 1 file
linearity_grid <- arrangeGrob(grobs = linearity_plots, ncol = 2)
ggsave("logit_linearity_check.png", linearity_grid,
       width = 12, height = 18, dpi = 300, bg = "white")
cat("Linearity plots saved to logit_linearity_check.png\n")


# 5. Sample size check
# Rule of thumb: 10 events per predictor

cat("\nSample size check:\n")
n_predictors <- 6
p_star <- mean(train_2025$is_shutdown == 1)
required_n <- ceiling(10 * n_predictors / p_star)
actual_n   <- nrow(train_2025)

cat("Number of predictors:", n_predictors, "\n")
cat("Shutdown rate (p*):", round(p_star, 3), "\n")
cat("Required sample size:", required_n, "\n")
cat("Actual sample size:", actual_n, "\n")
cat("Sufficient sample size:",
    ifelse(actual_n >= required_n, "YES", "NO"), "\n")


# 6. Influential observations
# Using Cook's distance to identify outliers driving results

cat("\nInfluential observations — Cook's distance:\n")
cooks_d <- cooks.distance(model_2025)
n_influential <- sum(cooks_d > 4 / nrow(train_2025))
cat("Observations with Cook's D > 4/n:",
    n_influential, "\n")
cat("Threshold (4/n):",
    round(4 / nrow(train_2025), 5), "\n")

# showing the top 10 most influential
cat("\nTop 10 most influential observations:\n")
influential_df <- train_2025 %>%
  mutate(cooks_d = cooks_d,
         obs_num = row_number()) %>%
  arrange(desc(cooks_d)) %>%
  select(obs_num, player_name, game_year, inning,
         is_shutdown, threat_score, cooks_d) %>%
  head(10)
print(influential_df, width = Inf)


# 7. Overall model fit
# Using Hosmer-Lemeshow GoF test

cat("\nHosmer-Lemeshow goodness of fit test:\n")
hl_test <- hoslem.test(
  train_2025$is_shutdown,
  fitted(model_2025),
  g = 10
)
print(hl_test)
cat("Interpretation: p > 0.05 suggests adequate model fit\n")


# -------------------------------------------------------
# STEP 5D: generating out-of-sample predictions & computing SRAE
# -------------------------------------------------------

preds_2023 <- sio_outcomes %>%
  filter(game_year == 2023) %>%
  mutate(
    expected_shutdown_prob = predict(
      model_2023, newdata = ., type = "response"
    )
  )

preds_2024 <- sio_outcomes %>%
  filter(game_year == 2024) %>%
  mutate(
    expected_shutdown_prob = predict(
      model_2024, newdata = ., type = "response"
    )
  )

preds_2025 <- sio_outcomes %>%
  filter(game_year == 2025) %>%
  mutate(
    expected_shutdown_prob = predict(
      model_2025, newdata = ., type = "response"
    )
  )

# combining all 3 years
sio_outcomes <- bind_rows(preds_2023, preds_2024, preds_2025) %>%
  mutate(
    srae = is_shutdown - expected_shutdown_prob
  )

cat("\nOut-of-sample expected shutdown prob summary:\n")
print(summary(sio_outcomes$expected_shutdown_prob))
cat("\nSRAE summary:\n")
print(summary(sio_outcomes$srae))
cat("Sum of all SRAE:", round(sum(sio_outcomes$srae), 4), "\n")
cat("True shutdown rate:", round(mean(sio_outcomes$is_shutdown), 3), "\n")
cat("Mean expected shutdown prob:",
    round(mean(sio_outcomes$expected_shutdown_prob), 3), "\n")


# -------------------------------------------------------
# STEP 5E: leaderboard with minimum 10 SIOs
# -------------------------------------------------------

leaderboard_10 <- sio_outcomes %>%
  group_by(pitcher, player_name) %>%
  summarise(
    sio_count              = n(),
    true_shutdowns         = sum(is_shutdown),
    shutdown_rate          = round(mean(is_shutdown), 3),
    expected_shutdowns     = round(sum(expected_shutdown_prob), 2),
    expected_shutdown_rate = round(mean(expected_shutdown_prob), 3),
    total_srae             = round(sum(srae), 3),
    srae_per_sio           = round(mean(srae), 4),
    mean_threat            = round(mean(threat_score), 3),
    .groups                = "drop"
  ) %>%
  filter(sio_count >= 10) %>%
  arrange(desc(total_srae))

cat("\nPitchers qualifying (min 10 SIOs):", nrow(leaderboard_10), "\n")

cat("\nTop 20 by total SRAE:\n")
print(leaderboard_10 %>%
        select(player_name, sio_count, true_shutdowns,
               shutdown_rate, expected_shutdown_rate,
               total_srae, srae_per_sio, mean_threat) %>%
        head(20), n = 20)

cat("\nBottom 20 by total SRAE:\n")
print(leaderboard_10 %>%
        select(player_name, sio_count, true_shutdowns,
               shutdown_rate, expected_shutdown_rate,
               total_srae, srae_per_sio, mean_threat) %>%
        tail(20), n = 20)


# -------------------------------------------------------
# STEP 5F: year over year consistency - 3 seasons
# -------------------------------------------------------

yoy_list <- list()
for(yr in c(2023, 2024, 2025)) {
  yoy_list[[as.character(yr)]] <- sio_outcomes %>%
    filter(game_year == yr) %>%
    group_by(pitcher, player_name) %>%
    summarise(
      sio_count    = n(),
      total_srae   = round(sum(srae), 3),
      srae_per_sio = round(mean(srae), 4),
      .groups      = "drop"
    ) %>%
    filter(sio_count >= 5) %>%
    rename(
      !!paste0("sio_count_", yr)    := sio_count,
      !!paste0("total_srae_", yr)   := total_srae,
      !!paste0("srae_per_sio_", yr) := srae_per_sio
    )
}

yoy_3 <- yoy_list[["2023"]] %>%
  inner_join(yoy_list[["2024"]], by = c("pitcher", "player_name")) %>%
  inner_join(yoy_list[["2025"]], by = c("pitcher", "player_name"))

yoy_23_24 <- yoy_list[["2023"]] %>%
  inner_join(yoy_list[["2024"]], by = c("pitcher", "player_name"))

yoy_24_25 <- yoy_list[["2024"]] %>%
  inner_join(yoy_list[["2025"]], by = c("pitcher", "player_name"))

cat("Pitchers with 5+ SIOs in all three years:", nrow(yoy_3), "\n")
cat("Pitchers with 5+ SIOs in 2023 and 2024:", nrow(yoy_23_24), "\n")
cat("Pitchers with 5+ SIOs in 2024 and 2025:", nrow(yoy_24_25), "\n")

cat("\nYoY correlation 2023-2024 (total SRAE):",
    round(cor(yoy_23_24$total_srae_2023,
              yoy_23_24$total_srae_2024), 3), "\n")
cat("YoY correlation 2024-2025 (total SRAE):",
    round(cor(yoy_24_25$total_srae_2024,
              yoy_24_25$total_srae_2025), 3), "\n")

cat("\nYoY correlation 2023-2024 (SRAE per SIO):",
    round(cor(yoy_23_24$srae_per_sio_2023,
              yoy_23_24$srae_per_sio_2024), 3), "\n")
cat("YoY correlation 2024-2025 (SRAE per SIO):",
    round(cor(yoy_24_25$srae_per_sio_2024,
              yoy_24_25$srae_per_sio_2025), 3), "\n")

cat("\nThree-year SRAE comparison:\n")
print(yoy_3 %>% arrange(desc(total_srae_2024)), n = 20)


# split-half reliability check within-season internal consistency

split_half <- sio_outcomes %>%
  group_by(pitcher, player_name, game_year) %>%
  mutate(sio_num = row_number(),
         half    = if_else(sio_num <= n()/2, "first", "second")) %>%
  group_by(pitcher, player_name, game_year, half) %>%
  summarise(srae_per = mean(srae), n = n(), .groups = "drop") %>%
  filter(n >= 3) %>%
  pivot_wider(names_from = half,
              values_from = c(srae_per, n)) %>%
  filter(!is.na(srae_per_first), !is.na(srae_per_second))

split_half_r <- round(cor(split_half$srae_per_first,
                          split_half$srae_per_second), 3)

cat("\nSplit-half reliability check:\n")
cat("Pitchers included:", nrow(split_half), "\n")
cat("Split-half correlation (r):", split_half_r, "\n")
cat("Interpretation: within-season internal consistency\n")


# bootstrap SE analysis - empirical justification for 8 SIO minimum threshold

# how many pitchers have exactly 8 SIOs
sio_outcomes %>%
  group_by(pitcher, player_name) %>%
  summarise(sio_count = n(), .groups = "drop") %>%
  count(sio_count) %>%
  arrange(sio_count) %>%
  filter(sio_count <= 15) %>%
  print()

# how many qualify at different thresholds
cat("\nQualifiers at different thresholds:\n")
sio_outcomes %>%
  group_by(pitcher) %>%
  summarise(sio_count = n(), .groups = "drop") %>%
  summarise(
    n_5  = sum(sio_count >= 5),
    n_6  = sum(sio_count >= 6),
    n_7  = sum(sio_count >= 7),
    n_8  = sum(sio_count >= 8),
    n_9  = sum(sio_count >= 9),
    n_10 = sum(sio_count >= 10),
    n_12 = sum(sio_count >= 12),
    n_15 = sum(sio_count >= 15)
  ) %>%
  print()

set.seed(42)
n_boot <- 1000

se_by_n <- map_dfr(c(5, 6, 7, 8, 10, 12, 15), function(n_sios) {
  eligible <- sio_outcomes %>%
    group_by(pitcher) %>%
    filter(n() >= n_sios) %>%
    ungroup()
  
  boot_results <- map_dbl(1:n_boot, function(i) {
    eligible %>%
      group_by(pitcher) %>%
      slice_sample(n = n_sios) %>%
      summarise(srae_per = mean(srae), .groups = "drop") %>%
      pull(srae_per) %>%
      sd()
  })
  
  tibble(
    n_sios  = n_sios,
    mean_se = round(mean(boot_results), 4),
    sd_se   = round(sd(boot_results), 4)
  )
})

cat("\nBootstrap SE of SRAE per SIO by sample size:\n")
print(se_by_n)
cat("\nSE drop from 5 to 8 SIOs:",
    round((se_by_n$mean_se[1] - se_by_n$mean_se[4]) /
            se_by_n$mean_se[1] * 100, 1), "%\n")
cat("SE drop from 8 to 15 SIOs:",
    round((se_by_n$mean_se[4] - se_by_n$mean_se[7]) /
            se_by_n$mean_se[4] * 100, 1), "%\n")


# -------------------------------------------------------
# STEP 5G: LI Weighting: adding li_weight to sio_outcomes
# Normalizing li_tango so mean weight = 1.0
# This preserves the scale of SRAE while giving higher-leverage SIOs
# proportionally more influence
# -------------------------------------------------------

sio_outcomes <- sio_outcomes %>%
  mutate(
    li_weight  = li_tango / mean(li_tango, na.rm = TRUE),
    srae_weighted = srae * li_weight
  )

cat("LI weight summary:\n")
print(summary(sio_outcomes$li_weight))
cat("\nWeighted SRAE summary:\n")
print(summary(sio_outcomes$srae_weighted))


# -------------------------------------------------------
# STEP 5H: rebuilding leaderboard with weighted SRAE
# -------------------------------------------------------

leaderboard_combined <- sio_outcomes %>%
  group_by(pitcher, player_name) %>%
  summarise(
    sio_count              = n(),
    true_shutdowns         = sum(is_shutdown),
    shutdown_rate          = round(mean(is_shutdown), 3),
    expected_shutdowns     = round(sum(expected_shutdown_prob), 2),
    expected_shutdown_rate = round(mean(expected_shutdown_prob), 3),
    total_srae             = round(sum(srae), 3),
    total_srae_weighted    = round(sum(srae_weighted), 3),
    srae_per_sio           = round(mean(srae), 4),
    srae_per_sio_weighted  = round(mean(srae_weighted), 4),
    mean_li                = round(mean(li_tango), 3),
    mean_threat            = round(mean(threat_score), 3),
    .groups                = "drop"
  ) %>%
  filter(sio_count >= 8) %>%
  arrange(desc(total_srae_weighted))

cat("\nPitchers qualifying (min 8 SIOs):", nrow(leaderboard_combined), "\n")

cat("\nTop 20 by weighted SRAE:\n")
print(leaderboard_combined %>%
        select(player_name, sio_count, true_shutdowns,
               shutdown_rate, total_srae, total_srae_weighted,
               srae_per_sio, srae_per_sio_weighted, mean_li) %>%
        head(20), n = 20)

cat("\nBottom 20 by weighted SRAE:\n")
print(leaderboard_combined %>%
        select(player_name, sio_count, true_shutdowns,
               shutdown_rate, total_srae, total_srae_weighted,
               srae_per_sio, srae_per_sio_weighted, mean_li) %>%
        tail(20), n = 20)

# checking how much the ranking changes with weighting
rank_comparison <- leaderboard_combined %>%
  mutate(
    rank_unweighted = rank(-total_srae),
    rank_weighted   = rank(-total_srae_weighted),
    rank_change     = rank_unweighted - rank_weighted
  ) %>%
  arrange(desc(abs(rank_change))) %>%
  select(player_name, sio_count, mean_li,
         total_srae, total_srae_weighted,
         rank_unweighted, rank_weighted, rank_change)

cat("\nBiggest rank changes from LI weighting:\n")
print(rank_comparison %>% head(20), n = 20)

# correlation between weighted and unweighted
cat("\nCorrelation weighted vs unweighted total SRAE:",
    round(cor(leaderboard_combined$total_srae,
              leaderboard_combined$total_srae_weighted), 3), "\n")
cat("Correlation weighted vs unweighted per SIO:",
    round(cor(leaderboard_combined$srae_per_sio,
              leaderboard_combined$srae_per_sio_weighted), 3), "\n")


cat("\nConstruct validity:\n")
cat("Correlation shutdown_rate vs srae_per_sio_weighted:",
    round(cor(leaderboard_combined$shutdown_rate,
              leaderboard_combined$srae_per_sio_weighted), 3), "\n")
cat("Correlation mean_threat vs srae_per_sio_weighted:",
    round(cor(leaderboard_combined$mean_threat,
              leaderboard_combined$srae_per_sio_weighted), 3), "\n")
cat("Correlation mean_li vs srae_per_sio_weighted:",
    round(cor(leaderboard_combined$mean_li,
              leaderboard_combined$srae_per_sio_weighted), 3), "\n")

