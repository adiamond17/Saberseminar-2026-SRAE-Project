# ***Run this file first***


# Loading in needed libraries (for all 7 files)
library(tidyverse)
library(arrow)
library(rvest)
library(slider)
library(tidymodels)
library(xgboost)
library(baseballr)
library(ggplot2)
library(ggrepel)
library(slider)
library(purrr)
library(lmtest)
library(car)
library(gridExtra)
library(ResourceSelection)


data_all <- read_parquet("all_pbp.parquet")

# That data read in included many years, I just want to use 2023-2025:
data <- data_all %>%
  filter(
    game_type == "R",
    format(as.Date(game_date), "%Y") %in% c("2023", "2024", "2025")
  )

cat("Years in data:", sort(unique(data$game_year)), "\n")
cat("Total rows:", nrow(data), "\n")

# -------------------------------------------------------
# STEP 1A: Pulling Tom Tango's Win Expectancy Table
# -------------------------------------------------------

we_raw <- read_html("https://tangotiger.net/we.html") %>%
  html_table(fill = TRUE)

we_table <- we_raw[[1]]

colnames(we_table) <- c("inning", "topbot", "outs", "runners",
                        "m5", "m4", "m3", "m2", "m1",
                        "tie", "p1", "p2", "p3", "p4", "p5")

we_table <- we_table %>%
  filter(inning != "Inn") %>%
  mutate(across(c(inning, outs), as.integer)) %>%
  mutate(across(m5:p5, ~ as.numeric(na_if(as.character(.), ""))))

we_long <- we_table %>%
  pivot_longer(
    cols = m5:p5,
    names_to = "score_diff_label",
    values_to = "win_exp"
  ) %>%
  mutate(
    score_diff = case_when(
      score_diff_label == "m5" ~ -5L,
      score_diff_label == "m4" ~ -4L,
      score_diff_label == "m3" ~ -3L,
      score_diff_label == "m2" ~ -2L,
      score_diff_label == "m1" ~ -1L,
      score_diff_label == "tie" ~ 0L,
      score_diff_label == "p1" ~ 1L,
      score_diff_label == "p2" ~ 2L,
      score_diff_label == "p3" ~ 3L,
      score_diff_label == "p4" ~ 4L,
      score_diff_label == "p5" ~ 5L
    )
  ) %>%
  filter(!is.na(win_exp)) %>%
  select(inning, topbot, outs, runners, score_diff, win_exp)

we_long <- we_long %>%
  mutate(topbot = if_else(topbot == "Bottom", "Bot", topbot))

we_li <- we_long %>%
  group_by(inning, topbot, outs, runners) %>%
  summarise(
    li_tango = max(win_exp, na.rm = TRUE) - min(win_exp, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(li_tango = li_tango / mean(li_tango, na.rm = TRUE))

# -------------------------------------------------------
# STEP 1B: reducing data to just last pitch of each PA
# -------------------------------------------------------

pa_level <- data %>%
  arrange(game_pk, at_bat_number, pitch_number) %>%
  group_by(game_pk, at_bat_number) %>%
  slice_tail(n = 1) %>%
  ungroup()

# -------------------------------------------------------
# STEP 1C: score & runner state at START of each half-inning
# -------------------------------------------------------

inning_start_states <- pa_level %>%
  mutate(
    half_inning_order = (inning - 1) * 2 + if_else(inning_topbot == "Bot", 1, 0)
  ) %>%
  arrange(game_pk, half_inning_order, at_bat_number) %>%
  group_by(game_pk, inning, inning_topbot) %>%
  slice_head(n = 1) %>%
  ungroup() %>%
  mutate(
    runner_state = case_when(
      on_1b == 0 & on_2b == 0 & on_3b == 0 ~ "Empty",
      on_1b != 0 & on_2b == 0 & on_3b == 0 ~ "1B only",
      on_1b == 0 & on_2b != 0 & on_3b == 0 ~ "2B only",
      on_1b == 0 & on_2b == 0 & on_3b != 0 ~ "3B only",
      on_1b != 0 & on_2b != 0 & on_3b == 0 ~ "1B & 2B",
      on_1b != 0 & on_2b == 0 & on_3b != 0 ~ "1B & 3B",
      on_1b == 0 & on_2b != 0 & on_3b != 0 ~ "2B & 3B",
      on_1b != 0 & on_2b != 0 & on_3b != 0 ~ "Loaded",
      TRUE ~ "Empty"
    ),
    score_diff_home    = home_score - away_score,
    score_diff_capped  = pmax(pmin(score_diff_home, 5L), -5L)
  ) %>%
  select(
    game_pk, inning, inning_topbot,
    inning_start_home_score = home_score,
    inning_start_away_score = away_score,
    inning_start_win_exp    = home_win_exp,
    pitcher,
    player_name,
    home_team, away_team,
    game_date,
    pitcher_days_since_prev_game,
    runner_state,
    score_diff_home,
    score_diff_capped
  )

# -------------------------------------------------------
# STEP 1D: score state at END of each half-inning
# -------------------------------------------------------

inning_end_states <- pa_level %>%
  mutate(
    half_inning_order = (inning - 1) * 2 + if_else(inning_topbot == "Bot", 1, 0)
  ) %>%
  arrange(game_pk, half_inning_order, at_bat_number) %>%
  group_by(game_pk, inning, inning_topbot) %>%
  slice_tail(n = 1) %>%
  ungroup() %>%
  select(
    game_pk, inning, inning_topbot,
    inning_end_home_score = post_home_score,
    inning_end_away_score = post_away_score
  )

# -------------------------------------------------------
# STEP 1E: joining and computing run differentials
# -------------------------------------------------------

inning_states <- inning_start_states %>%
  left_join(inning_end_states, by = c("game_pk", "inning", "inning_topbot")) %>%
  mutate(
    half_inning_order        = (inning - 1) * 2 + if_else(inning_topbot == "Bot", 1, 0),
    pre_inning_score_diff    = inning_start_home_score - inning_start_away_score,
    post_inning_score_diff   = inning_end_home_score - inning_end_away_score,
  )

# -------------------------------------------------------
# STEP 1F: lag variables and lead change flag
# -------------------------------------------------------

inning_states <- inning_states %>%
  group_by(game_pk) %>%
  arrange(half_inning_order, .by_group = TRUE) %>%
  mutate(
    prev_post_score_diff   = lag(post_inning_score_diff),
    prev_pre_score_diff    = lag(pre_inning_score_diff),
    prev_half_inning_order = lag(half_inning_order),
    prev_topbot            = lag(inning_topbot)
  ) %>%
  ungroup() %>%
  mutate(
    is_consecutive = (half_inning_order - prev_half_inning_order) == 1,
    lead_change_flag = case_when(
      is.na(prev_post_score_diff) ~ FALSE,
      !is_consecutive ~ FALSE,
      # home team just batted & took the lead: away pitcher protects in next top inning
      inning_topbot == "Top" &
        prev_topbot == "Bot" &
        prev_pre_score_diff <= 0 &
        prev_post_score_diff > 0
      ~ TRUE,
      # away team just batted & took the lead: home pitcher protects in next bottom inning
      inning_topbot == "Bot" &
        prev_topbot == "Top" &
        prev_pre_score_diff >= 0 &
        prev_post_score_diff < 0
      ~ TRUE,
      # home team just tied it: away pitcher protects in next top inning
      inning_topbot == "Top" &
        prev_topbot == "Bot" &
        prev_pre_score_diff < 0 &
        prev_post_score_diff == 0
      ~ TRUE,
      # away team just tied it: home pitcher protects in next bottom inning
      inning_topbot == "Bot" &
        prev_topbot == "Top" &
        prev_pre_score_diff > 0 &
        prev_post_score_diff == 0
      ~ TRUE,
      TRUE ~ FALSE
    )
  )

# -------------------------------------------------------
# STEP 1G: join Tom Tango's LI to inning states
# -------------------------------------------------------

inning_states <- inning_states %>%
  mutate(
    li_tango = case_when(
      is.na(inning_start_win_exp) ~ NA_real_,
      inning_start_win_exp <= 0 | inning_start_win_exp >= 1 ~ 0,
      TRUE ~ 1 / (4 * inning_start_win_exp * (1 - inning_start_win_exp))
    )
  )

# -------------------------------------------------------
# STEP 1H: build the Shutdown Inning Opportunity (SIO) table
# -------------------------------------------------------

sio_table <- inning_states %>%
  filter(
    lead_change_flag == TRUE,
    !is.na(li_tango),
    li_tango >= 1.25,
    inning >= 3,
    inning <= 9,
    pre_inning_score_diff >= -3,
    pre_inning_score_diff <= 3
  ) %>%
  mutate(
    fielding_run_diff = case_when(
      inning_topbot == "Top" ~ pre_inning_score_diff,
      inning_topbot == "Bot" ~ -pre_inning_score_diff
    )
  ) %>%
  filter(fielding_run_diff >= 0, fielding_run_diff <= 3) %>%
  select(
    game_pk, game_date, inning, inning_topbot,
    pitcher, player_name,
    home_team, away_team,
    fielding_run_diff,
    li_tango,
    inning_start_win_exp,
    pitcher_days_since_prev_game
  )

cat("Total SIOs identified:", nrow(sio_table), "\n")
cat("Unique pitchers:", n_distinct(sio_table$pitcher), "\n")
cat("\nSIOs by run differential:\n")
print(table(sio_table$fielding_run_diff))
cat("\nSIOs by inning:\n")
print(table(sio_table$inning))
cat("\nLI distribution:\n")
print(summary(sio_table$li_tango))

