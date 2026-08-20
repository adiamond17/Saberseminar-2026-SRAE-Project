# ***Run this file seventh***


# Top 5 in leaderboard by weighted SRAE
cat("TOP 5 BY WEIGHTED SRAE:\n")
leaderboard_combined %>%
  arrange(desc(total_srae_weighted)) %>%
  select(player_name, sio_count, shutdown_rate,
         expected_shutdown_rate, total_srae_weighted) %>%
  head(5) %>%
  print()

# Bottom 5 in leaderboard by weighted SRAE
cat("\nBOTTOM 5 BY WEIGHTED SRAE:\n")
leaderboard_combined %>%
  arrange(total_srae_weighted) %>%
  select(player_name, sio_count, shutdown_rate,
         expected_shutdown_rate, total_srae_weighted) %>%
  head(5) %>%
  print()


# -------------------------------------------------------
# STEP 7A: SIO distribution by inning
# -------------------------------------------------------

sio_inning_dist <- sio_table %>%
  count(inning) %>%
  mutate(
    pct       = n / sum(n),
    late_game = if_else(inning >= 7, "Innings 7-9", "Innings 3-6")
  )

p_inning <- ggplot(sio_inning_dist,
                   aes(x = factor(inning), y = n, fill = late_game)) +
  geom_col(width = 0.7, alpha = 0.9) +
  geom_text(aes(label = paste0(round(pct * 100, 1), "%")),
            vjust = -0.5, size = 3.5, fontface = "bold",
            color = "gray20") +
  scale_fill_manual(
    values = c("Innings 7-9" = "#003087",
               "Innings 3-6" = "#E87722")
  ) +
  labs(
    title    = "Shutdown Inning Opportunities by Inning (2023-2025)",
    subtitle = "2,619 Total SIOs | Minimum LI 1.25 | Innings 3-9",
    x        = "Inning",
    y        = "Number of SIOs",
    fill     = NULL,
  ) +
  theme_bw(base_size = 12) +
  theme(
    plot.title       = element_text(face = "bold", size = 16,
                                    hjust = 0.5),
    plot.subtitle    = element_text(size = 13, hjust = 0.5,
                                    color = "gray30"),
    plot.caption     = element_text(size = 9, color = "gray50",
                                    hjust = 0.5),
    plot.background  = element_rect(fill = "white", color = "black",
                                    linewidth = 0.8),
    panel.background = element_rect(fill = "white"),
    panel.border     = element_rect(color = "black",
                                    linewidth = 0.8),
    panel.grid.minor   = element_blank(),
    panel.grid.major.x = element_blank(),
    panel.grid.major.y = element_line(color = "gray90",
                                      linewidth = 0.4),
    legend.position    = "bottom",
    legend.background  = element_rect(fill = "white",
                                      color = "gray80"),
    axis.title  = element_text(size = 11, face = "bold"),
    axis.text   = element_text(size = 10, color = "gray20"),
    plot.margin = margin(t = 12, r = 16, b = 12, l = 12)
  )

print(p_inning)
ggsave("sio_by_inning_2023_2025.png", p_inning,
       width = 10, height = 6, dpi = 300, bg = "white")


# -------------------------------------------------------
# STEP 7B: shutdown rate vs SRAE per SIO scatter
# -------------------------------------------------------

plot1_data <- final_leaderboard %>%
  mutate(
    quadrant = case_when(
      shutdown_rate >= mean(shutdown_rate) & srae_per_sio >= 0 ~ "High Rate, Positive SRAE",
      shutdown_rate >= mean(shutdown_rate) & srae_per_sio < 0  ~ "High Rate, Negative SRAE",
      shutdown_rate < mean(shutdown_rate)  & srae_per_sio >= 0 ~ "Low Rate, Positive SRAE",
      shutdown_rate < mean(shutdown_rate)  & srae_per_sio < 0  ~ "Low Rate, Negative SRAE"
    )
  )

r_val <- round(cor(final_leaderboard$shutdown_rate,
                   final_leaderboard$srae_per_sio), 3)

p_scatter <- ggplot(plot1_data,
                    aes(x = shutdown_rate, y = srae_per_sio,
                        label = player_name, color = quadrant)) +
  geom_hline(yintercept = 0, linetype = "dashed",
             color = "gray50", linewidth = 0.5) +
  geom_vline(xintercept = mean(plot1_data$shutdown_rate),
             linetype = "dashed", color = "gray50",
             linewidth = 0.5) +
  geom_point(size = 3.5, alpha = 0.85) +
  geom_text_repel(size = 3.2, max.overlaps = 30,
                  box.padding = 0.5, show.legend = FALSE,
                  fontface = "bold") +
  annotate("text",
           x = 0.72, y = min(plot1_data$srae_per_sio) + 0.01,
           label = paste0("r = ", r_val),
           size = 4.5, color = "gray30", fontface = "italic") +
  scale_color_manual(
    values = c(
      "High Rate, Positive SRAE" = "#1a6e3c",
      "High Rate, Negative SRAE" = "#2166ac",
      "Low Rate, Positive SRAE"  = "#f4a320",
      "Low Rate, Negative SRAE"  = "#b2182b"
    )
  ) +
  scale_x_continuous(labels = scales::percent_format(accuracy = 1),
                     limits = c(0, 0.85)) +
  labs(
    title    = "Shutdown Rate vs SRAE Per SIO (2023-2025)",
    subtitle = "Pitchers with 8+ Shutdown Inning Opportunities",
    x        = "Actual Shutdown Rate",
    y        = "SRAE Per SIO",
    color    = NULL,
    caption  = "Dashed lines indicate sample means | SRAE = Shutdown Rate Above Expected"
  ) +
  theme_bw(base_size = 12) +
  theme(
    plot.title    = element_text(face = "bold", size = 16,
                                 hjust = 0.5,
                                 margin = margin(b = 6)),
    plot.subtitle = element_text(size = 14, hjust = 0.5,
                                 color = "gray30",
                                 margin = margin(b = 10)),
    plot.caption  = element_text(size = 9, color = "gray50",
                                 hjust = 0.5,
                                 margin = margin(t = 8)),
    plot.background  = element_rect(fill = "white", color = "black",
                                    linewidth = 0.8),
    panel.background = element_rect(fill = "white"),
    panel.border     = element_rect(color = "black",
                                    linewidth = 0.8),
    panel.grid.minor = element_blank(),
    panel.grid.major = element_line(color = "gray90",
                                    linewidth = 0.4),
    legend.position   = "bottom",
    legend.background = element_rect(fill = "white",
                                     color = "gray80"),
    legend.key        = element_rect(fill = "white"),
    legend.text       = element_text(size = 10),
    legend.margin     = margin(t = 4, b = 4, l = 6, r = 6),
    axis.title  = element_text(size = 11, face = "bold"),
    axis.text   = element_text(size = 10, color = "gray20"),
    plot.margin = margin(t = 12, r = 16, b = 12, l = 12)
  )

print(p_scatter)
ggsave("srae_scatter_2023_2025.png", p_scatter,
       width = 10, height = 7, dpi = 300, bg = "white")


# -------------------------------------------------------
# STEP 7C: top and bottom 10 weighted SRAE bar chart
# -------------------------------------------------------

top10    <- leaderboard_combined %>% arrange(desc(total_srae_weighted)) %>% head(10)
bottom10 <- leaderboard_combined %>% arrange(total_srae_weighted) %>% head(10)

bar_data <- bind_rows(top10, bottom10) %>%
  distinct(player_name, .keep_all = TRUE) %>%
  mutate(
    bar_color   = if_else(total_srae_weighted >= 0,
                          "Above Expected", "Below Expected"),
    player_name = factor(player_name,
                         levels = arrange(., total_srae_weighted)$player_name)
  )

p_bar <- ggplot(bar_data,
                aes(x = player_name, y = total_srae_weighted,
                    fill = bar_color)) +
  geom_col(width = 0.7, alpha = 0.9) +
  geom_hline(yintercept = 0, linewidth = 0.5, color = "gray30") +
  geom_text(
    aes(
      label = paste0(true_shutdowns, "/", sio_count),
      hjust = if_else(total_srae_weighted >= 0, -0.15, 1.15)
    ),
    size  = 3,
    color = "gray20"
  ) +
  coord_flip() +
  scale_fill_manual(
    values = c("Above Expected" = "#003087",
               "Below Expected" = "#E87722")
  ) +
  scale_y_continuous(
    limits = c(-10, 9),
    breaks = seq(-9, 8, by = 1)
  ) +
  labs(
    title    = "LI-Weighted SRAE Leaders and Trailers (2023-2025)",
    subtitle = "Top and Bottom 10 | Min. 8 Shutdown Inning Opportunities\nLabels show actual shutdowns / total SIOs",
    x        = NULL,
    y        = "Total LI-Weighted SRAE",
    fill     = NULL,
    caption  = "SRAE = actual shutdowns minus expected shutdowns given pre-inning batter quality and game state"
  ) +
  theme_bw(base_size = 12) +
  theme(
    plot.title       = element_text(face = "bold", size = 16,
                                    hjust = 0.5),
    plot.subtitle    = element_text(size = 13, hjust = 0.5,
                                    color = "gray30"),
    plot.caption     = element_text(size = 9, color = "gray50",
                                    hjust = 0.5),
    plot.background  = element_rect(fill = "white", color = "black",
                                    linewidth = 0.8),
    panel.background = element_rect(fill = "white"),
    panel.border     = element_rect(color = "black",
                                    linewidth = 0.8),
    panel.grid.minor   = element_blank(),
    panel.grid.major.y = element_blank(),
    legend.position    = "bottom",
    legend.background  = element_rect(fill = "white",
                                      color = "gray80"),
    axis.title  = element_text(size = 11, face = "bold"),
    axis.text   = element_text(size = 10, color = "gray20"),
    plot.margin = margin(t = 12, r = 16, b = 12, l = 12)
  )

print(p_bar)
ggsave("srae_bar_2023_2025.png", p_bar,
       width = 10, height = 8, dpi = 300, bg = "white")


# -------------------------------------------------------
# STEP 7D: variable importance chart
# -------------------------------------------------------

vi_data <- xgb_fit %>%
  extract_fit_parsnip() %>%
  vip::vi() %>%
  mutate(
    Variable = case_when(
      Variable == "max_xwoba"        ~ "Max xwOBA",
      Variable == "mean_xwoba"       ~ "Mean xwOBA",
      Variable == "inning"           ~ "Inning",
      Variable == "li_tango"         ~ "Leverage Index",
      Variable == "pitcher_days_rest"~ "Pitcher Days Rest",
      Variable == "park_factor"      ~ "Park Factor",
      Variable == "platoon_adv_pct"  ~ "Platoon Advantage %",
      Variable == "fielding_run_diff"~ "Run Differential",
      TRUE ~ Variable
    ),
    pct       = round(Importance * 100, 1),
    bar_color = if_else(Variable %in% c("Max xwOBA", "Mean xwOBA"),
                        "Batter Quality", "Supporting Feature")
  ) %>%
  arrange(Importance) %>%
  mutate(Variable = factor(Variable, levels = Variable))

p_vi <- ggplot(vi_data,
               aes(x = Variable, y = pct, fill = bar_color)) +
  geom_col(width = 0.65, alpha = 0.9) +
  geom_text(aes(label = paste0(pct, "%")),
            hjust = -0.15, size = 3.5, fontface = "bold",
            color = "gray20") +
  coord_flip() +
  scale_fill_manual(
    values = c("Batter Quality"    = "#003087",
               "Supporting Feature" = "#E87722")
  ) +
  scale_y_continuous(limits = c(0, 55)) +
  labs(
    title    = "XGBoost Threat Model - Variable Importance",
    subtitle = "2023-2025 | Trained on 2023-2024, Tested on 2025",
    x        = NULL,
    y        = "Importance (%)",
    fill     = NULL,
  ) +
  theme_bw(base_size = 12) +
  theme(
    plot.title       = element_text(face = "bold", size = 16,
                                    hjust = 0.5),
    plot.subtitle    = element_text(size = 13, hjust = 0.5,
                                    color = "gray30"),
    plot.caption     = element_text(size = 9, color = "gray50",
                                    hjust = 0.5),
    plot.background  = element_rect(fill = "white", color = "black",
                                    linewidth = 0.8),
    panel.background = element_rect(fill = "white"),
    panel.border     = element_rect(color = "black",
                                    linewidth = 0.8),
    panel.grid.minor   = element_blank(),
    panel.grid.major.y = element_blank(),
    panel.grid.major.x = element_line(color = "gray90",
                                      linewidth = 0.4),
    legend.position    = "bottom",
    legend.background  = element_rect(fill = "white",
                                      color = "gray80"),
    axis.title  = element_text(size = 11, face = "bold"),
    axis.text   = element_text(size = 10, color = "gray20"),
    plot.margin = margin(t = 12, r = 16, b = 12, l = 12)
  )

print(p_vi)
ggsave("srae_variable_importance_2023_2025.png", p_vi,
       width = 10, height = 6, dpi = 300, bg = "white")


# -------------------------------------------------------
# STEP 7E: calibration plot - predicted vs actual
# Decile buckets only, no individual point scatter
# -------------------------------------------------------

# calibration table
cal_check_final <- xgb_fit %>%
  predict(model_data) %>%
  bind_cols(model_data %>% select(mean_woba_allowed)) %>%
  mutate(decile = ntile(.pred, 10)) %>%
  group_by(decile) %>%
  summarise(
    mean_predicted = round(mean(.pred), 3),
    actual_mean    = round(mean(mean_woba_allowed), 3),
    n              = n(),
    .groups        = "drop"
  )

print(cal_check_final)


cal_data <- xgb_fit %>%
  predict(model_data) %>%
  bind_cols(model_data %>% select(mean_woba_allowed)) %>%
  rename(predicted = .pred,
         actual    = mean_woba_allowed)

cal_deciles <- cal_data %>%
  mutate(decile = ntile(predicted, 10)) %>%
  group_by(decile) %>%
  summarise(
    mean_predicted = mean(predicted),
    actual_mean    = mean(actual),
    n              = n(),
    .groups        = "drop"
  )

p_cal <- ggplot(cal_deciles,
                aes(x = mean_predicted,
                    y = actual_mean)) +
  geom_abline(slope = 1, intercept = 0,
              linetype = "dashed", color = "gray40",
              linewidth = 0.8) +
  geom_line(color = "#003087", linewidth = 1.2) +
  geom_point(color = "#E87722", size = 5) +
  scale_x_continuous(
    limits = c(0.10, 0.45),
    labels = scales::number_format(accuracy = 0.01)
  ) +
  scale_y_continuous(
    limits = c(0.08, 0.45),
    labels = scales::number_format(accuracy = 0.01)
  ) +
  labs(
    title    = "XGBoost Threat Model - Calibration Plot",
    subtitle = "Predicted vs Actual Mean xwOBA Allowed by Decile | 2023-2025",
    x        = "Mean Predicted xwOBA (Decile)",
    y        = "Mean Actual xwOBA (Decile)",
    caption  = "Dashed line = perfect calibration | Orange points = decile means | Navy line = model fit"
  ) +
  theme_bw(base_size = 12) +
  theme(
    plot.title       = element_text(face = "bold", size = 16,
                                    hjust = 0.5),
    plot.subtitle    = element_text(size = 13, hjust = 0.5,
                                    color = "gray30"),
    plot.caption     = element_text(size = 9, color = "gray50",
                                    hjust = 0.5),
    plot.background  = element_rect(fill = "white", color = "black",
                                    linewidth = 0.8),
    panel.background = element_rect(fill = "white"),
    panel.border     = element_rect(color = "black",
                                    linewidth = 0.8),
    panel.grid.minor = element_blank(),
    panel.grid.major = element_line(color = "gray90",
                                    linewidth = 0.4),
    axis.title  = element_text(size = 11, face = "bold"),
    axis.text   = element_text(size = 10, color = "gray20"),
    plot.margin = margin(t = 12, r = 16, b = 12, l = 12)
  )

ggsave("srae_calibration_2023_2025.png", p_cal,
       width = 10, height = 6, dpi = 300, bg = "white")
cat("Calibration plot saved\n")


# -------------------------------------------------------
# STEP 7F: expected shutdown probability visualizations
# -------------------------------------------------------

# density plot of expected shutdown probabilities
p_esp_density <- ggplot(sio_outcomes,
                        aes(x = expected_shutdown_prob)) +
  geom_density(fill = "#003087", alpha = 0.3,
               color = "#003087", linewidth = 1) +
  geom_vline(xintercept = mean(sio_outcomes$expected_shutdown_prob),
             linetype = "dashed", color = "#E87722",
             linewidth = 1) +
  annotate("text",
           x = mean(sio_outcomes$expected_shutdown_prob) + 0.04,
           y = 2.8,
           label = paste0("Mean = ",
                          round(mean(sio_outcomes$expected_shutdown_prob), 3)),
           color = "#E87722", fontface = "bold", size = 4) +
  scale_x_continuous(
    limits = c(0, 1),
    labels = scales::percent_format(accuracy = 1)
  ) +
  labs(
    title    = "Distribution of Expected Shutdown Probability",
    subtitle = "2,540 SIOs | 2023-2025",
    x        = "Expected Shutdown Probability",
    y        = "Density",
  ) +
  theme_bw(base_size = 12) +
  theme(
    plot.title       = element_text(face = "bold", size = 16,
                                    hjust = 0.5),
    plot.subtitle    = element_text(size = 13, hjust = 0.5,
                                    color = "gray30"),
    plot.caption     = element_text(size = 9, color = "gray50",
                                    hjust = 0.5),
    plot.background  = element_rect(fill = "white", color = "black",
                                    linewidth = 0.8),
    panel.background = element_rect(fill = "white"),
    panel.border     = element_rect(color = "black",
                                    linewidth = 0.8),
    panel.grid.minor = element_blank(),
    panel.grid.major = element_line(color = "gray90",
                                    linewidth = 0.4),
    axis.title  = element_text(size = 11, face = "bold"),
    axis.text   = element_text(size = 10, color = "gray20"),
    plot.margin = margin(t = 12, r = 16, b = 12, l = 12)
  )

print(p_esp_density)
ggsave("srae_esp_density_2023_2025.png", p_esp_density,
       width = 10, height = 6, dpi = 300, bg = "white")


# -------------------------------------------------------
# Coefficient plot across the 3 models
# -------------------------------------------------------

# computing standard deviations of each predictor for standardization
predictor_sds <- sio_outcomes %>%
  summarise(
    threat_score      = sd(threat_score, na.rm = TRUE),
    fielding_run_diff = sd(fielding_run_diff, na.rm = TRUE),
    li_tango          = sd(li_tango, na.rm = TRUE),
    inning            = sd(inning, na.rm = TRUE),
    park_factor       = sd(park_factor, na.rm = TRUE),
    pitcher_days_rest = sd(pitcher_days_rest, na.rm = TRUE)
  ) %>%
  pivot_longer(everything(),
               names_to = "term",
               values_to = "sd_predictor")

# extracting & standardizing coefficients
extract_coefs_std <- function(model, season_label) {
  broom::tidy(model, conf.int = TRUE) %>%
    filter(term != "(Intercept)") %>%
    left_join(predictor_sds, by = "term") %>%
    mutate(
      estimate_std  = estimate  * sd_predictor,
      conf.low_std  = conf.low  * sd_predictor,
      conf.high_std = conf.high * sd_predictor,
      season        = season_label,
      term          = case_when(
        term == "threat_score"      ~ "Threat Score",
        term == "fielding_run_diff" ~ "Run Differential",
        term == "li_tango"          ~ "Leverage Index",
        term == "inning"            ~ "Inning",
        term == "park_factor"       ~ "Park Factor",
        term == "pitcher_days_rest" ~ "Pitcher Days Rest",
        TRUE ~ term
      )
    )
}

coef_data_std <- bind_rows(
  extract_coefs_std(model_2023, "Predicting 2023"),
  extract_coefs_std(model_2024, "Predicting 2024"),
  extract_coefs_std(model_2025, "Predicting 2025")
)

p_coefs <- ggplot(coef_data_std,
                  aes(x = estimate_std, y = term,
                      color = season, shape = season)) +
  geom_vline(xintercept = 0, linetype = "dashed",
             color = "gray50", linewidth = 0.5) +
  geom_pointrange(aes(xmin = conf.low_std,
                      xmax = conf.high_std),
                  position = position_dodge(width = 0.5),
                  size = 0.6) +
  scale_color_manual(
    values = c("Predicting 2023" = "#003087",
               "Predicting 2024" = "#E87722",
               "Predicting 2025" = "#1a6e3c")
  ) +
  labs(
    title    = "Logistic Model Coefficients - Leave-One-Season-Out",
    subtitle = "Using standardized coefficients | Error bars = 95% CI",
    x        = "Standardized Coefficient Estimate",
    y        = NULL,
    color    = NULL,
    shape    = NULL,
  ) +
  theme_bw(base_size = 12) +
  theme(
    plot.title       = element_text(face = "bold", size = 16,
                                    hjust = 0.5),
    plot.subtitle    = element_text(size = 13, hjust = 0.5,
                                    color = "gray30"),
    plot.caption     = element_text(size = 9, color = "gray50",
                                    hjust = 0.5),
    plot.background  = element_rect(fill = "white", color = "black",
                                    linewidth = 0.8),
    panel.background = element_rect(fill = "white"),
    panel.border     = element_rect(color = "black",
                                    linewidth = 0.8),
    panel.grid.minor = element_blank(),
    panel.grid.major = element_line(color = "gray90",
                                    linewidth = 0.4),
    legend.position   = "bottom",
    legend.background = element_rect(fill = "white",
                                     color = "gray80"),
    axis.title  = element_text(size = 11, face = "bold"),
    axis.text   = element_text(size = 10, color = "gray20"),
    plot.margin = margin(t = 12, r = 16, b = 12, l = 12)
  )

ggsave("srae_coef_plot_2023_2025.png", p_coefs,
       width = 10, height = 6, dpi = 300, bg = "white")
cat("Coefficient plot saved\n")


# -------------------------------------------------------
# STEP 7G: LI weighting rank movers table
# -------------------------------------------------------

rank_movers <- leaderboard_combined %>%
  mutate(
    rank_unweighted = rank(-total_srae),
    rank_weighted   = rank(-total_srae_weighted),
    rank_change     = rank_unweighted - rank_weighted
  ) %>%
  arrange(desc(rank_change)) %>%
  select(player_name, sio_count, mean_li,
         total_srae, total_srae_weighted,
         rank_unweighted, rank_weighted, rank_change)

# top 5 movers up the leaderboard
top_movers <- rank_movers %>%
  head(5) %>%
  mutate(direction = "▲ Moved Up")

# top 5 movers down the leaderboard
bottom_movers <- rank_movers %>%
  tail(5) %>%
  arrange(rank_change) %>%
  mutate(direction = "▼ Moved Down")

movers_table <- bind_rows(top_movers, bottom_movers) %>%
  select(
    Player       = player_name,
    SIOs         = sio_count,
    `Mean LI`    = mean_li,
    `Unweighted Rank` = rank_unweighted,
    `Weighted Rank`   = rank_weighted,
    `Rank Change`     = rank_change,
    Direction    = direction
  )

cat("\nLI Weighting Rank Movers:\n")
print(movers_table, n = 10)


# -------------------------------------------------------
# STEP 7H: Year over year stability plot
# All year pairs pooled, previous vs next season
# -------------------------------------------------------

yoy_pooled <- bind_rows(
  yoy_23_24 %>%
    select(pitcher, player_name,
           srae_prev = srae_per_sio_2023,
           srae_curr = srae_per_sio_2024),
  yoy_24_25 %>%
    select(pitcher, player_name,
           srae_prev = srae_per_sio_2024,
           srae_curr = srae_per_sio_2025)
)

r_pooled <- round(cor(yoy_pooled$srae_prev,
                      yoy_pooled$srae_curr), 3)

cat("Pooled YoY correlation:", r_pooled, "\n")
cat("Total observations:", nrow(yoy_pooled), "\n")

p_yoy <- ggplot(yoy_pooled,
                aes(x = srae_prev, y = srae_curr)) +
  geom_hline(yintercept = 0, linetype = "dashed",
             color = "gray70", linewidth = 0.5) +
  geom_vline(xintercept = 0, linetype = "dashed",
             color = "gray70", linewidth = 0.5) +
  geom_point(size = 4, color = "#003087", alpha = 0.85) +
  geom_smooth(method = "lm", se = TRUE,
              color = "#E87722", linewidth = 1,
              alpha = 0.15) +
  annotate("text", x = Inf, y = Inf,
           label = paste0("r = ", r_pooled),
           size = 5, color = "gray30",
           fontface = "bold.italic",
           hjust = 1.2, vjust = 1.5) +
  labs(
    title    = "Year-Over-Year SRAE Per SIO Stability",
    subtitle = "Previous season vs next season | Minimum 5 SIOs each season",
    x        = "SRAE Per SIO - Previous Season",
    y        = "SRAE Per SIO - Next Season"
  ) +
  theme_bw(base_size = 12) +
  theme(
    plot.title       = element_text(face = "bold", size = 16,
                                    hjust = 0.5),
    plot.subtitle    = element_text(size = 13, hjust = 0.5,
                                    color = "gray30"),
    plot.background  = element_rect(fill = "white", color = "black",
                                    linewidth = 0.8),
    panel.background = element_rect(fill = "white"),
    panel.border     = element_rect(color = "black",
                                    linewidth = 0.8),
    panel.grid.minor = element_blank(),
    panel.grid.major = element_line(color = "gray90",
                                    linewidth = 0.4),
    axis.title  = element_text(size = 11, face = "bold"),
    axis.text   = element_text(size = 10, color = "gray20"),
    plot.margin = margin(t = 12, r = 16, b = 12, l = 12)
  )

ggsave("srae_yoy_stability.png", p_yoy,
       width = 10, height = 7, dpi = 300, bg = "white")
cat("YoY stability plot saved\n")


# -------------------------------------------------------
# STEP 7I: Construct validity scatter plots
# ERA, ERA-, FIP, SIERA vs weighted SRAE per SIO
# Top 5 and bottom 5 pitchers from weighted leaderboard labeled only
# -------------------------------------------------------

# identifying top 5 & bottom 5 by total weighted SRAE
top5_names <- val_data %>%
  arrange(desc(total_srae_weighted)) %>%
  slice_head(n = 5) %>%
  pull(player_name)

bottom5_names <- val_data %>%
  arrange(total_srae_weighted) %>%
  slice_head(n = 5) %>%
  pull(player_name)

label_names <- c(top5_names, bottom5_names)

val_data_plot <- val_data %>%
  mutate(
    show_label  = player_name %in% label_names,
    point_color = case_when(
      player_name %in% top5_names    ~ "Top 5 SRAE",
      player_name %in% bottom5_names ~ "Bottom 5 SRAE",
      TRUE                            ~ "Other"
    )
  )

# generating a shared theme for all 4 plots
validity_theme <- theme_bw(base_size = 12) +
  theme(
    plot.title       = element_text(face = "bold", size = 14,
                                    hjust = 0.5),
    plot.subtitle    = element_text(size = 11, hjust = 0.5,
                                    color = "gray30"),
    plot.caption     = element_text(size = 9, color = "gray50",
                                    hjust = 0.5),
    plot.background  = element_rect(fill = "white", color = "black",
                                    linewidth = 0.8),
    panel.background = element_rect(fill = "white"),
    panel.border     = element_rect(color = "black",
                                    linewidth = 0.8),
    panel.grid.minor = element_blank(),
    panel.grid.major = element_line(color = "gray90",
                                    linewidth = 0.4),
    legend.position   = "bottom",
    legend.background = element_rect(fill = "white",
                                     color = "gray80"),
    axis.title  = element_text(size = 10, face = "bold"),
    axis.text   = element_text(size = 9, color = "gray20"),
    plot.margin = margin(t = 12, r = 16, b = 12, l = 12)
  )

# and a shared color scale
validity_colors <- scale_color_manual(
  values = c("Top 5 SRAE"    = "#E87722",
             "Bottom 5 SRAE" = "#003087",
             "Other"         = "gray70")
)

# now a function to build each plot cleanly
build_validity_plot <- function(y_var, y_label,
                                ref_line, r_val,
                                title_text, caption_text) {
  ggplot(val_data_plot,
         aes(x = srae_per_sio_weighted,
             y = .data[[y_var]])) +
    geom_hline(yintercept = ref_line, linetype = "dashed",
               color = "gray70", linewidth = 0.5) +
    geom_vline(xintercept = 0, linetype = "dashed",
               color = "gray70", linewidth = 0.5) +
    geom_smooth(method = "lm", se = TRUE,
                color = "#E87722", linewidth = 1,
                alpha = 0.15) +
    geom_point(data = val_data_plot %>%
                 filter(point_color == "Other"),
               color = "gray70", size = 2.5, alpha = 0.6) +
    geom_point(data = val_data_plot %>%
                 filter(point_color != "Other"),
               aes(color = point_color),
               size = 4, alpha = 0.9) +
    geom_text_repel(
      data = val_data_plot %>% filter(show_label),
      aes(label = player_name, color = point_color),
      size = 3.5, fontface = "bold",
      box.padding = 0.5, max.overlaps = 20,
      show.legend = FALSE
    ) +
    validity_colors +
    annotate("text",
             x = Inf, y = Inf,
             label = paste0("r = ", round(r_val, 3)),
             size = 4.5, color = "gray30",
             fontface = "bold.italic",
             hjust = 1.2, vjust = 1.5) +
    labs(
      title    = title_text,
      subtitle = "Minimum 8 SIOs | n = 81",
      x        = "Weighted SRAE Per SIO",
      y        = y_label,
      color    = NULL,
      caption  = NULL
    ) +
    validity_theme
}

# Building all 4 plots

p_era <- build_validity_plot(
  y_var       = "fg_ERA",
  y_label     = "ERA",
  ref_line    = mean(val_data$fg_ERA, na.rm = TRUE),
  r_val       = cor(val_data$srae_per_sio_weighted,
                    val_data$fg_ERA,
                    use = "complete.obs"),
  title_text  = "Weighted SRAE Per SIO vs ERA (2023-2025)"
)

p_era_minus <- build_validity_plot(
  y_var       = "fg_ERA-",
  y_label     = "ERA-",
  ref_line    = 100,
  r_val       = cor(val_data$srae_per_sio_weighted,
                    val_data$`fg_ERA-`,
                    use = "complete.obs"),
  title_text  = "Weighted SRAE Per SIO vs ERA- (2023-2025)",
)

p_fip <- build_validity_plot(
  y_var       = "fg_FIP",
  y_label     = "FIP",
  ref_line    = mean(val_data$fg_FIP, na.rm = TRUE),
  r_val       = cor(val_data$srae_per_sio_weighted,
                    val_data$fg_FIP,
                    use = "complete.obs"),
  title_text  = "Weighted SRAE Per SIO vs FIP (2023-2025)",
)

p_siera <- build_validity_plot(
  y_var       = "fg_SIERA",
  y_label     = "SIERA",
  ref_line    = mean(val_data$fg_SIERA, na.rm = TRUE),
  r_val       = cor(val_data$srae_per_sio_weighted,
                    val_data$fg_SIERA,
                    use = "complete.obs"),
  title_text  = "Weighted SRAE Per SIO vs SIERA (2023-2025)",
)

# Now saving all 4 plots
ggsave("srae_validity_era_2023_2025.png", p_era,
       width = 10, height = 7, dpi = 300, bg = "white")
ggsave("srae_validity_era_minus_2023_2025.png", p_era_minus,
       width = 10, height = 7, dpi = 300, bg = "white")
ggsave("srae_validity_fip_2023_2025.png", p_fip,
       width = 10, height = 7, dpi = 300, bg = "white")
ggsave("srae_validity_siera_2023_2025.png", p_siera,
       width = 10, height = 7, dpi = 300, bg = "white")

cat("All four validity plots saved\n")
cat("\nCorrelations:\n")
cat("ERA:   ", round(cor(val_data$srae_per_sio_weighted,
                         val_data$fg_ERA,
                         use = "complete.obs"), 3), "\n")
cat("ERA-:  ", round(cor(val_data$srae_per_sio_weighted,
                         val_data$`fg_ERA-`,
                         use = "complete.obs"), 3), "\n")
cat("FIP:   ", round(cor(val_data$srae_per_sio_weighted,
                         val_data$fg_FIP,
                         use = "complete.obs"), 3), "\n")
cat("SIERA: ", round(cor(val_data$srae_per_sio_weighted,
                         val_data$fg_SIERA,
                         use = "complete.obs"), 3), "\n")


# -------------------------------------------------------
# STEP 7J: SIO example used in my slides - Kevin Kelly
# -------------------------------------------------------

# showing top shutdown candidates sorted by expected shutdown probability
cat("TOP SHUTDOWN CANDIDATES BY LOWEST EXPECTED PROB (inning <= 8):\n")
sio_outcomes %>%
  left_join(
    sio_table %>% select(game_pk, inning, inning_topbot,
                         game_date, home_team, away_team),
    by = c("game_pk", "inning", "inning_topbot")
  ) %>%
  filter(!is.na(pitcher)) %>%
  filter(is_shutdown == 1, li_tango >= 2.0, inning <= 8) %>%
  arrange(expected_shutdown_prob) %>%
  select(player_name, game_date, inning, inning_topbot,
         home_team, away_team, threat_score, li_tango,
         expected_shutdown_prob, srae, srae_weighted,
         fielding_run_diff) %>%
  head(15) %>%
  print(width = Inf)


# Kelly SIO metrics
cat("\nKELLY SIO METRICS:\n")
sio_outcomes %>%
  filter(game_pk == 776485,
         inning == 8,
         inning_topbot == "Top") %>%
  select(player_name, threat_score, expected_shutdown_prob,
         li_tango, pressure, fielding_run_diff,
         is_shutdown, srae, srae_weighted, actual_wpa) %>%
  print(width = Inf)


# Kelly example batter details
cat("\nKELLY BATTER DETAILS (200 PA rolling xwOBA):\n")
sio_pa %>%
  filter(game_pk == 776485,
         inning == 8,
         inning_topbot == "Top") %>%
  arrange(at_bat_number) %>%
  group_by(at_bat_number) %>%
  slice_head(n = 1) %>%
  ungroup() %>%
  select(at_bat_number, batter, stand, p_throws,
         rolling_xwoba_200, platoon_adv_batter, des) %>%
  print(width = Inf)


# How did TB score to create the SIO in bottom 7th
cat("\nTB SCORING IN BOT 7TH:\n")
pa_level %>%
  filter(game_pk == 776485,
         inning == 7,
         inning_topbot == "Bot") %>%
  arrange(at_bat_number) %>%
  group_by(at_bat_number) %>%
  slice_tail(n = 1) %>%
  ungroup() %>%
  select(at_bat_number, des, home_score, away_score,
         post_home_score, post_away_score) %>%
  print(width = Inf)


# -------------------------------------------------------
# STEP 7K: rolling xwOBA window stability plot
# -------------------------------------------------------

p_stability <- ggplot(stability_results,
                      aes(x = window, y = r)) +
  geom_line(color = "#003087", linewidth = 1.2) +
  geom_point(color = "#003087", size = 3.5) +
  geom_vline(xintercept = 200, linetype = "dashed",
             color = "#E87722", linewidth = 1) +
  annotate("text", x = 205, y = 0.54,
           label = "Selected threshold\n200 PAs",
           color = "#E87722", size = 4,
           fontface = "bold", hjust = 0) +
  annotate("text", x = 205, y = 0.778,
           label = "r = 0.778",
           color = "#E87722", size = 3.5,
           fontface = "italic", hjust = 0) +
  geom_point(data = stability_results %>% filter(window == 200),
             color = "#E87722", size = 5) +
  scale_x_continuous(breaks = c(25, 50, 75, 100, 125,
                                150, 175, 200, 250,
                                300, 350, 400)) +
  scale_y_continuous(limits = c(0.50, 0.85),
                     breaks = seq(0.50, 0.85, by = 0.05)) +
  labs(
    title    = "Rolling xwOBA Window Size - Split-Half Reliability",
    subtitle = "Reliability stabilizes after 200 plate appearances",
    x        = "Rolling Window Size (Plate Appearances)",
    y        = "Split-Half Reliability (r)",
  ) +
  theme_bw(base_size = 12) +
  theme(
    plot.title       = element_text(face = "bold", size = 16,
                                    hjust = 0.5),
    plot.subtitle    = element_text(size = 13, hjust = 0.5,
                                    color = "gray30"),
    plot.caption     = element_text(size = 9, color = "gray50",
                                    hjust = 0.5),
    plot.background  = element_rect(fill = "white", color = "black",
                                    linewidth = 0.8),
    panel.background = element_rect(fill = "white"),
    panel.border     = element_rect(color = "black",
                                    linewidth = 0.8),
    panel.grid.minor = element_blank(),
    panel.grid.major = element_line(color = "gray90",
                                    linewidth = 0.4),
    axis.title  = element_text(size = 11, face = "bold"),
    axis.text   = element_text(size = 9, color = "gray20"),
    plot.margin = margin(t = 12, r = 16, b = 12, l = 12)
  )

ggsave("srae_xwoba_window_stability.png", p_stability,
       width = 10, height = 6, dpi = 300, bg = "white")
cat("Window stability plot saved\n")

