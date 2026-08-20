# ***Run this file fourth***


# -------------------------------------------------------
# STEP 4A: computing WPA for each PA within each SIO
# -------------------------------------------------------

sio_wpa <- sio_pa %>%
  group_by(game_pk, inning, inning_topbot, at_bat_number) %>%
  summarise(
    pa_delta_win_exp = sum(delta_home_win_exp, na.rm = TRUE),
    pitcher          = first(pitcher),
    player_name      = first(player_name),
    inning_topbot    = first(inning_topbot),
    .groups          = "drop"
  ) %>%
  mutate(
    pa_wpa_pitcher = case_when(
      inning_topbot == "Top" ~ -pa_delta_win_exp,
      inning_topbot == "Bot" ~  pa_delta_win_exp
    )
  )


# -------------------------------------------------------
# STEP 4B: aggregating WPA to SIO level
# -------------------------------------------------------

sio_wpa_inning <- sio_wpa %>%
  group_by(game_pk, inning, inning_topbot) %>%
  summarise(
    actual_wpa = sum(pa_wpa_pitcher, na.rm = TRUE),
    n_pa       = n(),
    .groups    = "drop"
  )


# -------------------------------------------------------
# STEP 4C: identifying walk-off SIOs for removal
# -------------------------------------------------------

walkoff_sios <- sio_pa %>%
  group_by(game_pk, inning, inning_topbot) %>%
  slice_tail(n = 1) %>%
  ungroup() %>%
  mutate(
    is_walkoff = inning_topbot == "Bot" &
      post_home_score > post_away_score &
      events %in% c("single", "double", "triple",
                    "home_run", "walk", "intent_walk",
                    "hit_by_pitch", "field_error",
                    "sac_fly", "fielders_choice")
  ) %>%
  filter(is_walkoff) %>%
  select(game_pk, inning, inning_topbot)

cat("Walk-off SIOs identified:", nrow(walkoff_sios), "\n")


# -------------------------------------------------------
# STEP 4D: building clean sio_outcomes with all components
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
    danger            = threat_normalized * pressure
  )

cat("SIOs after walk-off removal:", nrow(sio_outcomes), "\n")
cat("actual_wpa summary:\n")
print(summary(sio_outcomes$actual_wpa))
cat("pressure summary:\n")
print(summary(sio_outcomes$pressure))
cat("danger summary:\n")
print(summary(sio_outcomes$danger))

