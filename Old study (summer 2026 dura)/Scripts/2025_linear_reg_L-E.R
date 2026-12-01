old_data <- read.csv(
  "Old study (summer 2026 dura)/Data/2_3_data.csv",
  stringsAsFactors = FALSE
)

questionnaire_2m <- read.csv(
  "Old study (summer 2026 dura)/Data/2ms_form.csv",
  stringsAsFactors = FALSE
)

questionnaire_3m <- read.csv(
  "Old study (summer 2026 dura)/Data/3ms_form.csv",
  stringsAsFactors = FALSE
)
# ============================================================
# 1. EARLY TRAINING 1: FIRST 2 VALID TRIALS
# ============================================================

early_training_1 <- old_data %>%
  filter(
    phase == "training_1",
    !is.na(.data[[outcome_col]]),
    !is.na(phase_trial_num)
  ) %>%
  group_by(
    ppid_full,
    participant_base_id,
    speed,
    group
  ) %>%
  arrange(phase_trial_num, .by_group = TRUE) %>%
  slice_head(n = 2) %>%
  summarise(
    early_training_1 = mean(.data[[outcome_col]], na.rm = TRUE),
    .groups = "drop"
  )


# ============================================================
# 2. LATE TRAINING 1: LAST 2 VALID TRIALS
# ============================================================

late_training_1 <- old_data %>%
  filter(
    phase == "training_1",
    !is.na(.data[[outcome_col]]),
    !is.na(phase_trial_num)
  ) %>%
  group_by(
    ppid_full,
    participant_base_id,
    speed,
    group
  ) %>%
  arrange(phase_trial_num, .by_group = TRUE) %>%
  slice_tail(n = 2) %>%
  summarise(
    late_training_1 = mean(.data[[outcome_col]], na.rm = TRUE),
    .groups = "drop"
  )


# ============================================================
# 3. CALCULATE CHANGE SCORE
#    Late Training 1 - Early Training 1
# ============================================================

training_1_change <- early_training_1 %>%
  inner_join(
    late_training_1,
    by = c(
      "ppid_full",
      "participant_base_id",
      "speed",
      "group"
    )
  ) %>%
  mutate(
    change_score = late_training_1 - early_training_1
  )


# ============================================================
# 4. MERGE WITH QUESTIONNAIRE DATA
# ============================================================

analysis_data_training_1 <- training_1_change %>%
  left_join(
    old_questionnaire,
    by = c("participant_base_id", "speed")
  ) %>%
  filter(!is.na(group))


# Check participant numbers
analysis_data_training_1 %>%
  group_by(speed, group) %>%
  summarise(
    n_participants = n_distinct(participant_base_id),
    .groups = "drop"
  )


# ============================================================
# 5. FOUR SEPARATE LINEAR REGRESSION MODELS
# ============================================================

# 2.0 m/s - G1
model_2m_G1_training1 <- lm(
  change_score ~ gaming_frequency +
    vr_experience +
    sports_participation,
  data = analysis_data_training_1 %>%
    filter(speed == "2.0 m/s", group == "G1")
)

# 2.0 m/s - G2
model_2m_G2_training1 <- lm(
  change_score ~ gaming_frequency +
    vr_experience +
    sports_participation,
  data = analysis_data_training_1 %>%
    filter(speed == "2.0 m/s", group == "G2")
)

# 3.0 m/s - G1
model_3m_G1_training1 <- lm(
  change_score ~ gaming_frequency +
    vr_experience +
    sports_participation,
  data = analysis_data_training_1 %>%
    filter(speed == "3.0 m/s", group == "G1")
)

# 3.0 m/s - G2
model_3m_G2_training1 <- lm(
  change_score ~ gaming_frequency +
    vr_experience +
    sports_participation,
  data = analysis_data_training_1 %>%
    filter(speed == "3.0 m/s", group == "G2")
)


# ============================================================
# 6. VIEW REGRESSION RESULTS
# ============================================================

summary(model_2m_G1_training1)
summary(model_2m_G2_training1)
summary(model_3m_G1_training1)
summary(model_3m_G2_training1)


# Combined regression table
regression_results_training1 <- bind_rows(
  tidy(model_2m_G1_training1) %>%
    mutate(speed = "2.0 m/s", group = "G1"),
  
  tidy(model_2m_G2_training1) %>%
    mutate(speed = "2.0 m/s", group = "G2"),
  
  tidy(model_3m_G1_training1) %>%
    mutate(speed = "3.0 m/s", group = "G1"),
  
  tidy(model_3m_G2_training1) %>%
    mutate(speed = "3.0 m/s", group = "G2")
)

regression_results_training1


# ============================================================
# 7. GRAPH FUNCTION
#    Both groups together
#    LM lines + confidence intervals + dashed LOESS
# ============================================================

group_colors <- c(
  "G1" = "#ff0404",
  "G2" = "darkgreen"
)

graph_theme <- theme_classic() +
  theme(
    legend.position = "right",
    text = element_text(size = 12),
    axis.title = element_text(size = 13),
    plot.title = element_text(size = 14, face = "bold")
  )


make_graph_training1 <- function(data, predictor, predictor_label, speed_value) {
  
  ggplot(
    data,
    aes(
      x = .data[[predictor]],
      y = change_score,
      color = group
    )
  ) +
    
    geom_point(
      size = 2.5,
      alpha = 0.75
    ) +
    
    # Linear regression line and confidence interval
    geom_smooth(
      aes(fill = group),
      method = "lm",
      formula = y ~ x,
      se = TRUE,
      alpha = 0.15,
      linewidth = 1,
      show.legend = FALSE
    ) +
    
    # LOESS curve
    geom_smooth(
      method = "loess",
      formula = y ~ x,
      se = FALSE,
      linetype = "dashed",
      linewidth = 1,
      show.legend = FALSE
    ) +
    
    scale_color_manual(
      values = group_colors,
      name = "Group"
    ) +
    
    scale_fill_manual(
      values = group_colors
    ) +
    
    labs(
      title = paste(
        predictor_label,
        "vs Training 1 Change -",
        speed_value
      ),
      x = predictor_label,
      y = "Change Score (Late Training 1 - Early Training 1)"
    ) +
    
    graph_theme
}


# ============================================================
# 8. CREATE SIX GRAPHS
# ============================================================

# ----------------------------
# 2.0 m/s
# ----------------------------

data_2m_training1 <- analysis_data_training_1 %>%
  filter(speed == "2.0 m/s")

graph_2m_gaming_training1 <- make_graph_training1(
  data_2m_training1,
  "gaming_frequency",
  "Gaming Frequency",
  "2.0 m/s"
)

graph_2m_vr_training1 <- make_graph_training1(
  data_2m_training1,
  "vr_experience",
  "VR Experience",
  "2.0 m/s"
)

graph_2m_sports_training1 <- make_graph_training1(
  data_2m_training1,
  "sports_participation",
  "Sports Participation",
  "2.0 m/s"
)


# ----------------------------
# 3.0 m/s
# ----------------------------

data_3m_training1 <- analysis_data_training_1 %>%
  filter(speed == "3.0 m/s")

graph_3m_gaming_training1 <- make_graph_training1(
  data_3m_training1,
  "gaming_frequency",
  "Gaming Frequency",
  "3.0 m/s"
)

graph_3m_vr_training1 <- make_graph_training1(
  data_3m_training1,
  "vr_experience",
  "VR Experience",
  "3.0 m/s"
)

graph_3m_sports_training1 <- make_graph_training1(
  data_3m_training1,
  "sports_participation",
  "Sports Participation",
  "3.0 m/s"
)


# ============================================================
# 9. DISPLAY THE SIX GRAPHS
# ============================================================

graph_2m_gaming_training1
graph_2m_vr_training1
graph_2m_sports_training1

graph_3m_gaming_training1
graph_3m_vr_training1
graph_3m_sports_training1
