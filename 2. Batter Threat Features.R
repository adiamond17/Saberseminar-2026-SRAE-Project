# ***Run this file second***


# -------------------------------------------------------
# STEP 2A: identifying all PAs within each SIO
# -------------------------------------------------------

sio_pa <- pa_level %>%
  inner_join(
    sio_table %>% select(game_pk, inning, inning_topbot,
                         fielding_run_diff, li_tango,
                         inning_start_win_exp,
                         pitcher_days_since_prev_game),
    by = c("game_pk", "inning", "inning_topbot")
  ) %>%
  arrange(game_pk, inning, inning_topbot, at_bat_number)

cat("Total PAs within SIOs:", nrow(sio_pa), "\n")
cat("Unique SIOs represented:",
    n_distinct(paste(sio_pa$game_pk,
                     sio_pa$inning,
                     sio_pa$inning_topbot)), "\n")

cat("\nEvents within SIOs:\n")
print(table(sio_pa$events))

# -------------------------------------------------------
# STEP 2B: SP vs RP breakdown by inning across SIOs
# -------------------------------------------------------

starters <- pa_level %>%
  filter(inning == 1) %>%
  select(game_pk, inning_topbot, pitcher) %>%
  distinct() %>%
  mutate(is_starter = TRUE)

sio_pa %>%
  group_by(game_pk, inning, inning_topbot) %>%
  slice_head(n = 1) %>%
  ungroup() %>%
  inner_join(
    sio_table %>% select(game_pk, inning, inning_topbot),
    by = c("game_pk", "inning", "inning_topbot")
  ) %>%
  left_join(starters,
            by = c("game_pk", "inning_topbot", "pitcher")) %>%
  mutate(
    pitcher_type = if_else(is_starter == TRUE,
                           "Starter", "Reliever",
                           missing = "Reliever")
  ) %>%
  count(inning, pitcher_type) %>%
  pivot_wider(names_from = pitcher_type,
              values_from = n,
              values_fill = 0) %>%
  mutate(
    total        = Starter + Reliever,
    pct_starter  = round(Starter / total, 3),
    pct_reliever = round(Reliever / total, 3)
  ) %>%
  arrange(inning) %>%
  print()


# -------------------------------------------------------
# STEP 2C: empirically deriving optimal rolling
# xwOBA window size using split-half reliability analysis
# -------------------------------------------------------

# get each batter's PA history
batter_pa_history <- pa_level %>%
  filter(!is.na(estimated_woba_using_speedangle)) %>%
  arrange(batter, game_date, at_bat_number) %>%
  select(
    batter, game_date, game_pk, at_bat_number,
    xwoba = estimated_woba_using_speedangle
  )

# function to compute split-half reliability at a given window size
compute_splithhalf_r <- function(window_size) {
  
  # computing rolling xwOBA at this window size
  rolling <- batter_pa_history %>%
    group_by(batter) %>%
    arrange(game_date, at_bat_number, .by_group = TRUE) %>%
    mutate(
      rolling_xwoba = slide_dbl(
        xwoba, mean,
        .before   = window_size,
        .after    = -1,
        .complete = FALSE
      ),
      pa_count = slide_int(
        xwoba, length,
        .before   = window_size,
        .after    = -1,
        .complete = FALSE
      )
    ) %>%
    filter(pa_count >= window_size * 0.5) %>%
    ungroup()
  
  # splitting each batter's PAs into first and second half,
  # then correlating rolling xwOBA estimates
  split_r <- rolling %>%
    group_by(batter) %>%
    filter(n() >= 20) %>%
    mutate(
      half = if_else(row_number() <= n() / 2,
                     "first", "second")
    ) %>%
    group_by(batter, half) %>%
    summarise(
      mean_rolling = mean(rolling_xwoba, na.rm = TRUE),
      .groups      = "drop"
    ) %>%
    pivot_wider(names_from  = half,
                values_from = mean_rolling) %>%
    filter(!is.na(first), !is.na(second))
  
  tibble(
    window   = window_size,
    r        = round(cor(split_r$first,
                         split_r$second,
                         use = "complete.obs"), 4),
    n_batters = nrow(split_r)
  )
}

# testing window sizes from 25 to 400 PAs
cat("Computing split-half reliability across window sizes...\n")
cat("This may take a few minutes...\n")

window_sizes <- c(25, 50, 75, 100, 125, 150, 
                  175, 200, 250, 300, 350, 400)

stability_results <- map_dfr(window_sizes, compute_splithhalf_r)

cat("\nSplit-half reliability by rolling xwOBA window size:\n")
print(stability_results)

# finding where improvement flattens
stability_results <- stability_results %>%
  mutate(
    r_gain = r - lag(r),
    pct_gain = round((r - lag(r)) / lag(r) * 100, 2)
  )

cat("\nMarginal improvement in reliability by window size:\n")
print(stability_results)


# -------------------------------------------------------
# STEP 2D: computing rolling xwOBA for each batter window size of 200 PAs
# empirically derived in Step 2C
# Marginal gains drop below 1% beyond 200 PAs
# -------------------------------------------------------

cat("Total qualifying batter PAs for rolling calc:",
    nrow(batter_pa_history), "\n")

batter_rolling_xwoba <- batter_pa_history %>%
  group_by(batter) %>%
  arrange(game_date, at_bat_number, .by_group = TRUE) %>%
  mutate(
    rolling_xwoba_200 = slide_dbl(
      xwoba,
      mean,
      .before   = 200,
      .after    = -1,
      .complete = FALSE
    ),
    rolling_pa_count = slide_int(
      xwoba,
      length,
      .before   = 200,
      .after    = -1,
      .complete = FALSE
    )
  ) %>%
  ungroup() %>%
  mutate(
    rolling_xwoba_200 = if_else(
      rolling_pa_count < 25,
      NA_real_,
      rolling_xwoba_200
    )
  )

cat("Rolling xwOBA computed for",
    nrow(batter_rolling_xwoba), "PAs\n")
cat("NAs due to insufficient history:",
    sum(is.na(batter_rolling_xwoba$rolling_xwoba_200)), "\n")

# -------------------------------------------------------
# STEP 2E: joining rolling xwOBA to sio_pa
# Empirical Bayes shrinkage toward league average for batters with <200 qualifying PAs
# League average xwOBA by each year (2023-2025)
# Stabilization point k = 200 PAs (matches window size)
# Formula: (n * observed + k * prior) / (n + k)
# -------------------------------------------------------

# computing actual league average xwOBA from the data
actual_league_avg <- pa_level %>%
  filter(!is.na(estimated_woba_using_speedangle)) %>%
  summarise(
    league_avg_xwoba = round(mean(estimated_woba_using_speedangle), 4),
    median_xwoba     = round(median(estimated_woba_using_speedangle), 4),
    n_pas            = n()
  )

cat("League average xwOBA from your data (2023-2025):\n")
print(actual_league_avg)

# checking by season
pa_level %>%
  filter(!is.na(estimated_woba_using_speedangle)) %>%
  group_by(game_year) %>%
  summarise(
    league_avg = round(mean(estimated_woba_using_speedangle), 4),
    n_pas      = n(),
    .groups    = "drop"
  ) %>%
  print()

k_stabilization <- 200

league_avg_by_year <- tibble(
  game_year        = c(2023, 2024, 2025),
  league_avg_xwoba = c(0.320, 0.312, 0.315)
)

sio_pa <- sio_pa %>%
  select(-any_of(c("rolling_xwoba_200", "rolling_pa_count"))) %>%
  left_join(
    batter_rolling_xwoba %>%
      select(batter, game_pk, at_bat_number,
             rolling_xwoba_200, rolling_pa_count),
    by = c("batter", "game_pk", "at_bat_number")
  ) %>%
  left_join(league_avg_by_year,
            by = "game_year") %>%
  mutate(
    rolling_pa_count  = if_else(is.na(rolling_pa_count),
                                0L, rolling_pa_count),
    rolling_xwoba_200 = if_else(is.na(rolling_xwoba_200),
                                league_avg_xwoba,
                                rolling_xwoba_200),
    rolling_xwoba_200 = case_when(
      rolling_pa_count >= 200 ~ rolling_xwoba_200,
      TRUE ~
        (rolling_pa_count * rolling_xwoba_200 +
           k_stabilization * league_avg_xwoba) /
        (rolling_pa_count + k_stabilization)
    )
  ) %>%
  select(-league_avg_xwoba)

cat("\nRolling xwOBA summary after shrinkage:\n")
print(summary(sio_pa$rolling_xwoba_200))
cat("NAs remaining:", sum(is.na(sio_pa$rolling_xwoba_200)), "\n")

sio_pa %>%
  mutate(
    bucket = case_when(
      rolling_pa_count == 0  ~ "0 PAs (league avg)",
      rolling_pa_count < 200 ~ "1-199 PAs (shrinkage)",
      TRUE                    ~ "200+ PAs (full window)"
    )
  ) %>%
  count(bucket) %>%
  print()

cat("\nMean rolling xwOBA by season after shrinkage:\n")
sio_pa %>%
  group_by(game_year) %>%
  summarise(
    mean_xwoba = round(mean(rolling_xwoba_200), 4),
    .groups    = "drop"
  ) %>%
  print()


# -------------------------------------------------------
# STEP 2F: handedness and platoon features
# -------------------------------------------------------

sio_pa <- sio_pa %>%
  mutate(
    matchup = case_when(
      stand == "R" & p_throws == "R" ~ "RvR",
      stand == "L" & p_throws == "L" ~ "LvL",
      stand == "R" & p_throws == "L" ~ "RvL",
      stand == "L" & p_throws == "R" ~ "LvR",
      TRUE ~ "Unknown"
    ),
    platoon_adv_batter = if_else(stand == p_throws, 1L, 0L)
  )


# -------------------------------------------------------
# STEP 2G: season-specific park factors using FanGraphs Basic (5yr) park factors
# -------------------------------------------------------

park_factors_by_year <- read_csv("park_factors_2023_2025.csv") %>%
  select(
    game_year   = Season,
    team        = Team_Savant,
    park_factor = ParkFactor_Basic5yr
  )

cat("Park factors loaded:", nrow(park_factors_by_year), "rows\n")
cat("Seasons:", unique(park_factors_by_year$game_year), "\n")

# joining park factor using home team and game year
sio_pa <- sio_pa %>%
  select(-any_of("park_factor")) %>%
  left_join(
    park_factors_by_year,
    by = c("home_team" = "team", "game_year")
  ) %>%
  mutate(
    park_factor = if_else(is.na(park_factor),
                          100L,
                          as.integer(park_factor))
  )

cat("Park factor NAs:", sum(is.na(sio_pa$park_factor)), "\n")
cat("Park factor summary:\n")
print(summary(sio_pa$park_factor))

# spot check - verifying some season specific values
cat("\nSample park factor check by team and year:\n")
sio_pa %>%
  select(home_team, game_year, park_factor) %>%
  distinct() %>%
  filter(home_team %in% c("BAL", "COL", "SEA", "PHI", "MIL")) %>%
  arrange(home_team, game_year) %>%
  print()


# -------------------------------------------------------
# STEP 2H: PA-level outcome variable
# -------------------------------------------------------

sio_pa <- sio_pa %>%
  mutate(
    pa_woba_value = woba_value,
    reached_base = case_when(
      events %in% c("single", "double", "triple", "home_run",
                    "walk", "intent_walk", "hit_by_pitch",
                    "field_error", "catcher_interf") ~ 1L,
      events %in% c("field_out", "strikeout", "force_out",
                    "grounded_into_double_play", "double_play",
                    "strikeout_double_play", "sac_fly",
                    "sac_bunt", "sac_fly_double_play",
                    "fielders_choice",
                    "fielders_choice_out") ~ 0L,
      TRUE ~ NA_integer_
    )
  )

cat("Reached base distribution:\n")
print(table(sio_pa$reached_base, useNA = "always"))
cat("\nOBP within SIOs:",
    round(mean(sio_pa$reached_base, na.rm = TRUE), 3), "\n")

# -------------------------------------------------------
# STEP 2I: cleaning up duplicate days column as needed
# -------------------------------------------------------

if("pitcher_days_since_prev_game.x" %in% names(sio_pa)) {
  sio_pa <- sio_pa %>%
    select(-pitcher_days_since_prev_game.y) %>%
    rename(pitcher_days_since_prev_game =
             pitcher_days_since_prev_game.x)
}

# -------------------------------------------------------
# STEP 2J: platoon advantage among first 3 batters due up
# -------------------------------------------------------

first_three_batters <- sio_pa %>%
  group_by(game_pk, inning, inning_topbot) %>%
  arrange(at_bat_number, .by_group = TRUE) %>%
  slice_head(n = 3) %>%
  ungroup() %>%
  select(game_pk, inning, inning_topbot,
         at_bat_number, batter, stand, p_throws) %>%
  mutate(
    platoon_adv_batter = if_else(stand == p_throws, 1L, 0L)
  )

sio_platoon <- first_three_batters %>%
  group_by(game_pk, inning, inning_topbot) %>%
  summarise(
    platoon_adv_pct = round(mean(platoon_adv_batter), 3),
    .groups         = "drop"
  )

cat("SIOs with platoon data:", nrow(sio_platoon), "\n")
cat("NAs:", sum(is.na(sio_platoon$platoon_adv_pct)), "\n")

# -------------------------------------------------------
# STEP 2K: building inning-level outcome and feature table
# -------------------------------------------------------

sio_outcomes <- sio_pa %>%
  filter(!is.na(reached_base)) %>%
  group_by(game_pk, inning, inning_topbot) %>%
  summarise(
    any_baserunner    = as.integer(any(reached_base == 1)),
    any_run_scored    = as.integer(any(post_bat_score > bat_score)),
    n_pa              = n(),
    mean_woba_allowed = mean(pa_woba_value, na.rm = TRUE),
    mean_xwoba        = mean(rolling_xwoba_200, na.rm = TRUE),
    max_xwoba         = max(rolling_xwoba_200, na.rm = TRUE),
    park_factor       = first(park_factor),
    fielding_run_diff = first(fielding_run_diff),
    li_tango          = first(li_tango),
    inning            = first(inning),
    pitcher_days_rest = first(pitcher_days_since_prev_game),
    game_year         = first(game_year),
    .groups           = "drop"
  ) %>%
  mutate(
    pitcher_days_rest = if_else(
      is.na(pitcher_days_rest),
      median(pitcher_days_rest, na.rm = TRUE),
      as.double(pitcher_days_rest)
    ),
    # capping at 30 days to address non-linearity from
    # extreme returning from IL & AAA call up values
    pitcher_days_rest = pmin(pitcher_days_rest, 30)
  ) %>%
  left_join(
    sio_platoon %>%
      select(game_pk, inning, inning_topbot, platoon_adv_pct),
    by = c("game_pk", "inning", "inning_topbot")
  )

cat("\nSIO outcomes built:", nrow(sio_outcomes), "\n")
cat("Pitcher days rest after capping at 30:\n")
print(summary(sio_outcomes$pitcher_days_rest))
cat("NAs in pitcher_days_rest:",
    sum(is.na(sio_outcomes$pitcher_days_rest)), "\n")

