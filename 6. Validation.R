# ***Run this file sixth***


# -------------------------------------------------------
# STEP 6A: pulling FanGraphs data for all 3 seasons
# -------------------------------------------------------

fg_2023 <- fg_pitcher_leaders(
  startseason = 2023,
  endseason   = 2023,
  qual        = 0
)

fg_2024 <- fg_pitcher_leaders(
  startseason = 2024,
  endseason   = 2024,
  qual        = 0
)

fg_2025 <- fg_pitcher_leaders(
  startseason = 2025,
  endseason   = 2025,
  qual        = 0
)

cat("2023 pitchers:", nrow(fg_2023), "\n")
cat("2024 pitchers:", nrow(fg_2024), "\n")
cat("2025 pitchers:", nrow(fg_2025), "\n")


# -------------------------------------------------------
# STEP 6B: combining & aggregating across all 3 seasons
# -------------------------------------------------------

fg_combined <- bind_rows(fg_2023, fg_2024, fg_2025) %>%
  group_by(xMLBAMID, PlayerName) %>%
  summarise(
    fg_ERA       = weighted.mean(ERA, IP, na.rm = TRUE),
    fg_FIP       = weighted.mean(FIP, IP, na.rm = TRUE),
    fg_xFIP      = weighted.mean(xFIP, IP, na.rm = TRUE),
    fg_SIERA     = weighted.mean(SIERA, IP, na.rm = TRUE),
    `fg_ERA-`    = weighted.mean(`ERA-`, IP, na.rm = TRUE),
    `fg_FIP-`    = weighted.mean(`FIP-`, IP, na.rm = TRUE),
    `fg_xFIP-`   = weighted.mean(`xFIP-`, IP, na.rm = TRUE),
    fg_IP        = sum(IP, na.rm = TRUE),
    fg_pLI       = weighted.mean(pLI, IP, na.rm = TRUE),
    .groups      = "drop"
  ) %>%
  rename(pitcher = xMLBAMID)

cat("FanGraphs combined pitchers:", nrow(fg_combined), "\n")


# -------------------------------------------------------
# STEP 6C: joining to leaderboard
# -------------------------------------------------------

leaderboard_validated <- leaderboard_combined %>%
  left_join(
    fg_combined %>%
      select(pitcher, fg_ERA, fg_FIP, fg_xFIP,
             fg_SIERA, `fg_ERA-`, `fg_FIP-`, `fg_xFIP-`,
             fg_IP, fg_pLI),
    by = "pitcher"
  )

cat("Pitchers with FanGraphs data:",
    sum(!is.na(leaderboard_validated$fg_FIP)), "\n")
cat("Pitchers missing FanGraphs data:",
    sum(is.na(leaderboard_validated$fg_FIP)), "\n")


# -------------------------------------------------------
# STEP 6D: constructing validity correlations using unweighted SRAE
# -------------------------------------------------------

val_data <- leaderboard_validated %>%
  filter(!is.na(fg_FIP), fg_IP >= 20)

cat("\nPitchers in validation sample:", nrow(val_data), "\n")

cat("\nConstruct validity correlations (srae_per_sio vs):\n")
cat("ERA-:  ", round(cor(val_data$srae_per_sio,
                         val_data$`fg_ERA-`,
                         use = "complete.obs"), 3), "\n")
cat("FIP-:  ", round(cor(val_data$srae_per_sio,
                         val_data$`fg_FIP-`,
                         use = "complete.obs"), 3), "\n")
cat("xFIP-: ", round(cor(val_data$srae_per_sio,
                         val_data$`fg_xFIP-`,
                         use = "complete.obs"), 3), "\n")
cat("SIERA: ", round(cor(val_data$srae_per_sio,
                         val_data$fg_SIERA,
                         use = "complete.obs"), 3), "\n")
cat("pLI:   ", round(cor(val_data$srae_per_sio,
                         val_data$fg_pLI,
                         use = "complete.obs"), 3), "\n")


# -------------------------------------------------------
# STEP 6E: constructing validity correlations using weighted SRAE
# -------------------------------------------------------

cat("\nConstruct validity correlations (srae_per_sio_weighted vs):\n")
cat("ERA-:  ", round(cor(val_data$srae_per_sio_weighted,
                         val_data$`fg_ERA-`,
                         use = "complete.obs"), 3), "\n")
cat("FIP-:  ", round(cor(val_data$srae_per_sio_weighted,
                         val_data$`fg_FIP-`,
                         use = "complete.obs"), 3), "\n")
cat("xFIP-: ", round(cor(val_data$srae_per_sio_weighted,
                         val_data$`fg_xFIP-`,
                         use = "complete.obs"), 3), "\n")
cat("SIERA: ", round(cor(val_data$srae_per_sio_weighted,
                         val_data$fg_SIERA,
                         use = "complete.obs"), 3), "\n")
cat("pLI:   ", round(cor(val_data$srae_per_sio_weighted,
                         val_data$fg_pLI,
                         use = "complete.obs"), 3), "\n")

# -------------------------------------------------------
# STEP 6F: final leaderboards
# -------------------------------------------------------

# unweighted leaderboard
final_leaderboard <- leaderboard_validated %>%
  filter(!is.na(fg_FIP), fg_IP >= 20) %>%
  select(
    player_name, sio_count, true_shutdowns,
    shutdown_rate, expected_shutdown_rate,
    total_srae, srae_per_sio,
    mean_threat, fg_ERA, fg_FIP,
    fg_xFIP, fg_SIERA,
    `fg_ERA-`, `fg_FIP-`, `fg_xFIP-`,
    fg_pLI
  ) %>%
  arrange(desc(total_srae))

cat("\nFinal leaderboard unweighted (top 20):\n")
print(final_leaderboard %>% head(20), n = 20)

cat("\nFinal leaderboard unweighted (bottom 20):\n")
print(final_leaderboard %>% tail(20), n = 20)

# weighted leaderboard
final_leaderboard_weighted <- leaderboard_validated %>%
  filter(!is.na(fg_FIP), fg_IP >= 20) %>%
  select(
    player_name, sio_count, true_shutdowns,
    shutdown_rate, expected_shutdown_rate,
    total_srae, total_srae_weighted,
    srae_per_sio, srae_per_sio_weighted,
    mean_li, mean_threat,
    fg_ERA, fg_FIP, fg_xFIP, fg_SIERA,
    `fg_ERA-`, `fg_FIP-`, `fg_xFIP-`,
    fg_pLI
  ) %>%
  arrange(desc(total_srae_weighted))

cat("\nFinal leaderboard weighted (top 20):\n")
print(final_leaderboard_weighted %>% head(20), n = 20)

cat("\nFinal leaderboard weighted (bottom 20):\n")
print(final_leaderboard_weighted %>% tail(20), n = 20)


# -------------------------------------------------------
# STEP 6G: saving outputs
# -------------------------------------------------------

write_csv(final_leaderboard,
          "srae_leaderboard_2023_2025.csv")
write_csv(final_leaderboard_weighted,
          "srae_leaderboard_weighted_2023_2025.csv")
write_csv(sio_outcomes,
          "sio_outcomes_2023_2025.csv")

cat("\nFiles saved:\n")
cat("srae_leaderboard_2023_2025.csv\n")
cat("srae_leaderboard_weighted_2023_2025.csv\n")
cat("sio_outcomes_2023_2025.csv\n")


# -------------------------------------------------------
# STEP 6H: Predictive validity analysis
# Does previous season SRAE predict future season SRAE better than 
# already established metrics?
# -------------------------------------------------------

# building per-season SRAE leaderboards
srae_by_season <- sio_outcomes %>%
  group_by(pitcher, player_name, game_year) %>%
  summarise(
    sio_count     = n(),
    srae_total    = round(sum(srae), 3),
    srae_per_sio  = round(mean(srae), 4),
    shutdown_rate = round(mean(is_shutdown), 3),
    .groups       = "drop"
  ) %>%
  filter(sio_count >= 5)

cat("Pitchers with 5+ SIOs by season:\n")
print(table(srae_by_season$game_year))

# building consecutive year pairs
pred_23_24 <- srae_by_season %>%
  filter(game_year == 2023) %>%
  select(pitcher, player_name,
         srae_per_prev  = srae_per_sio,
         shutdown_prev  = shutdown_rate,
         sio_count_prev = sio_count) %>%
  inner_join(
    srae_by_season %>%
      filter(game_year == 2024) %>%
      select(pitcher,
             srae_per_curr  = srae_per_sio,
             shutdown_curr  = shutdown_rate,
             sio_count_curr = sio_count),
    by = "pitcher"
  )

pred_24_25 <- srae_by_season %>%
  filter(game_year == 2024) %>%
  select(pitcher, player_name,
         srae_per_prev  = srae_per_sio,
         shutdown_prev  = shutdown_rate,
         sio_count_prev = sio_count) %>%
  inner_join(
    srae_by_season %>%
      filter(game_year == 2025) %>%
      select(pitcher,
             srae_per_curr  = srae_per_sio,
             shutdown_curr  = shutdown_rate,
             sio_count_curr = sio_count),
    by = "pitcher"
  )

cat("\nPitchers in 2023→2024 pair:", nrow(pred_23_24), "\n")
cat("Pitchers in 2024→2025 pair:", nrow(pred_24_25), "\n")

# building season specific FanGraphs data
fg_by_season <- bind_rows(
  fg_2023 %>% mutate(game_year = 2023),
  fg_2024 %>% mutate(game_year = 2024),
  fg_2025 %>% mutate(game_year = 2025)
) %>%
  rename(pitcher = xMLBAMID) %>%
  select(pitcher, game_year, ERA, FIP, SIERA,
         K_pct, BB_pct, IP)

cat("\nFanGraphs seasons available:",
    sort(unique(fg_by_season$game_year)), "\n")
cat("Rows:", nrow(fg_by_season), "\n")

# joining previous season FanGraphs metrics to each year pair
pred_23_24 <- pred_23_24 %>%
  left_join(
    fg_by_season %>%
      filter(game_year == 2023) %>%
      select(pitcher,
             ERA_prev   = ERA,
             FIP_prev   = FIP,
             SIERA_prev = SIERA,
             Kpct_prev  = K_pct,
             IP_prev    = IP),
    by = "pitcher"
  )

pred_24_25 <- pred_24_25 %>%
  left_join(
    fg_by_season %>%
      filter(game_year == 2024) %>%
      select(pitcher,
             ERA_prev   = ERA,
             FIP_prev   = FIP,
             SIERA_prev = SIERA,
             Kpct_prev  = K_pct,
             IP_prev    = IP),
    by = "pitcher"
  )

# combining both year pairs
pred_combined <- bind_rows(
  pred_23_24 %>% mutate(year_pair = "2023→2024"),
  pred_24_25 %>% mutate(year_pair = "2024→2025")
)

cat("\nTotal observations pooled:", nrow(pred_combined), "\n")
cat("NAs in ERA_prev:",   sum(is.na(pred_combined$ERA_prev)), "\n")
cat("NAs in FIP_prev:",   sum(is.na(pred_combined$FIP_prev)), "\n")
cat("NAs in SIERA_prev:", sum(is.na(pred_combined$SIERA_prev)), "\n")
cat("NAs in Kpct_prev:",  sum(is.na(pred_combined$Kpct_prev)), "\n")

# predictive validity correlations
# previous season metric vs next season SRAE per SIO
metrics <- list(
  "SRAE per SIO"  = "srae_per_prev",
  "Shutdown Rate" = "shutdown_prev",
  "ERA"           = "ERA_prev",
  "FIP"           = "FIP_prev",
  "SIERA"         = "SIERA_prev",
  "K%"            = "Kpct_prev"
)

cat("\nPredictive validity — pooled across both year pairs:\n")
cat("Previous season metric → Next season SRAE per SIO\n")
cat("n =", nrow(pred_combined), "\n\n")

results <- map_dfr(names(metrics), function(metric_name) {
  col <- metrics[[metric_name]]
  r <- cor(pred_combined[[col]],
           pred_combined$srae_per_curr,
           use = "complete.obs")
  tibble(
    Metric    = metric_name,
    r         = round(r, 3),
    r_squared = round(r^2, 3),
    n         = sum(!is.na(pred_combined[[col]]) &
                      !is.na(pred_combined$srae_per_curr))
  )
}) %>%
  arrange(desc(abs(r)))

print(results)

# and by year pair separately
cat("\nBy year pair:\n")
for(yp in c("2023→2024", "2024→2025")) {
  cat("\n", yp, ":\n")
  pair_data <- pred_combined %>% filter(year_pair == yp)
  cat("n =", nrow(pair_data), "\n")
  map_dfr(names(metrics), function(metric_name) {
    col <- metrics[[metric_name]]
    r <- cor(pair_data[[col]],
             pair_data$srae_per_curr,
             use = "complete.obs")
    tibble(Metric = metric_name,
           r      = round(r, 3))
  }) %>%
    arrange(desc(abs(r))) %>%
    print()
}

