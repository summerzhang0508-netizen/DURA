
library(dplyr)
library(tidyr)
library(ggplot2)
library(broom)

# ============================================================
# 1. LOAD DATA
# ============================================================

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
# 2. QUESTIONNAIRE COLUMN NAMES
# ============================================================

gaming_col <- "How.often.do.you.play.video.games."

vr_col <- "How.often.do.you.use.virtual.augmented.reality.devices...Choose.the.lowest.number.that.applies."

sports_col <- "How.often.do.you.play.recreational.or.professional.sports...Choose.the.lowest.number.that.applies."


# ============================================================
# 3. CLEAN QUESTIONNAIRE DATA
# ============================================================

questionnaire_2m_clean <- questionnaire_2m %>%
  transmute(
    ppid_full = as.character(ppid_full),
    gaming_frequency = .data[[gaming_col]],
    vr_experience = .data[[vr_col]],
    sports_participation = .data[[sports_col]],
    speed = "2.0 m/s"
  )

questionnaire_3m_clean <- questionnaire_3m %>%
  transmute(
    ppid_full = as.character(ppid_full),
    gaming_frequency = .data[[gaming_col]],
    vr_experience = .data[[vr_col]],
    sports_participation = .data[[sports_col]],
    speed = "3.0 m/s"
  )

old_questionnaire <- bind_rows(
  questionnaire_2m_clean,
  questionnaire_3m_clean
) %>%
  mutate(
    gaming_frequency = trimws(tolower(gaming_frequency)),
    vr_experience = trimws(tolower(vr_experience)),
    sports_participation = trimws(tolower(sports_participation))
  )


# ============================================================
# 4. CONVERT QUESTIONNAIRE RESPONSES TO NUMBERS (0-4)
# ============================================================

old_questionnaire <- old_questionnaire %>%
  mutate(
    gaming_frequency = case_when(
      gaming_frequency == "never" ~ 0,
      gaming_frequency %in% c("once a year +", "rarely") ~ 1,
      gaming_frequency == "once a month" ~ 2,
      gaming_frequency == "once a week" ~ 3,
      gaming_frequency %in% c(
        "multiple times per week",
        "twice per week",
        "multiple times a week"
      ) ~ 4,
      TRUE ~ NA_real_
    ),
    
    vr_experience = case_when(
      vr_experience == "never" ~ 0,
      vr_experience == "once a year +" ~ 1,
      vr_experience == "once a month" ~ 2,
      vr_experience == "once a week" ~ 3,
      vr_experience %in% c(
        "multiple times per week",
        "multiple times a week"
      ) ~ 4,
      TRUE ~ NA_real_
    ),
    
    sports_participation = case_when(
      sports_participation == "never" ~ 0,
      sports_participation == "once a year +" ~ 1,
      sports_participation == "once a month" ~ 2,
      sports_participation == "once a week" ~ 3,
      sports_participation %in% c(
        "multiple times per week",
        "multiple times a week",
        "many times a week"
      ) ~ 4,
      TRUE ~ NA_real_
    )
  ) %>%
  mutate(
    participant_base_id = trimws(as.character(ppid_full))
  ) %>%
  select(
    participant_base_id,
    speed,
    gaming_frequency,
    vr_experience,
    sports_participation
  )


# ============================================================
# 5. PREPARE EXPERIMENTAL DATA
# ============================================================

old_data <- old_data %>%
  mutate(
    ppid_full = as.character(ppid_full),
    
    participant_base_id = sub(
      "_neg[23]$",
      "",
      ppid_full
    ),
    
    speed = case_when(
      grepl("_neg2$", ppid_full) ~ "2.0 m/s",
      grepl("_neg3$", ppid_full) ~ "3.0 m/s",
      TRUE ~ NA_character_
    ),
    
    # Group assignment from set_order
    group = case_when(
      set_order == "36_63" ~ "G1",
      set_order == "63_36" ~ "G2",
      TRUE ~ NA_character_
    )
  )


# ============================================================
# 6. CALCULATE EARLY TRAINING PERFORMANCE
#    Mean of the first 2 valid trials in each training phase
# ============================================================

outcome_col <- "flip_min_distance_mPCA_mean_bc"

early_training <- old_data %>%
  filter(
    phase %in% c("training_1", "training_2"),
    !is.na(.data[[outcome_col]]),
    !is.na(phase_trial_num)
  ) %>%
  group_by(
    ppid_full,
    participant_base_id,
    speed,
    group,
    phase
  ) %>%
  arrange(phase_trial_num, .by_group = TRUE) %>%
  slice_head(n = 2) %>%
  summarise(
    early_performance = mean(.data[[outcome_col]], na.rm = TRUE),
    trials_used = n(),
    .groups = "drop"
  )


# ============================================================
# 7. CALCULATE TRANSFER SCORE
#    Training 2 - Training 1
# ============================================================

transfer_scores <- early_training %>%
  select(
    ppid_full,
    participant_base_id,
    speed,
    group,
    phase,
    early_performance
  ) %>%
  pivot_wider(
    names_from = phase,
    values_from = early_performance
  ) %>%
  mutate(
    transfer_score = training_2 - training_1
  ) %>%
  filter(
    !is.na(transfer_score)
  )


# ============================================================
# 8. MERGE WITH QUESTIONNAIRE DATA
# ============================================================

analysis_data <- transfer_scores %>%
  left_join(
    old_questionnaire,
    by = c("participant_base_id", "speed")
  ) %>%
  filter(
    !is.na(group)
  )


# ============================================================
# 9. CHECK DATA
# ============================================================

# Participant counts by speed and group
analysis_data %>%
  group_by(speed, group) %>%
  summarise(
    n_participants = n(),
    .groups = "drop"
  )

# Check missing questionnaire data
analysis_data %>%
  summarise(
    missing_gaming = sum(is.na(gaming_frequency)),
    missing_vr = sum(is.na(vr_experience)),
    missing_sports = sum(is.na(sports_participation))
  )


# ============================================================
# 10. FOUR SEPARATE MULTIPLE LINEAR REGRESSION MODELS
# ============================================================

# 2.0 m/s - G1
model_2m_G1 <- lm(
  transfer_score ~ gaming_frequency +
    vr_experience +
    sports_participation,
  data = analysis_data %>%
    filter(speed == "2.0 m/s", group == "G1")
)

# 2.0 m/s - G2
model_2m_G2 <- lm(
  transfer_score ~ gaming_frequency +
    vr_experience +
    sports_participation,
  data = analysis_data %>%
    filter(speed == "2.0 m/s", group == "G2")
)

# 3.0 m/s - G1
model_3m_G1 <- lm(
  transfer_score ~ gaming_frequency +
    vr_experience +
    sports_participation,
  data = analysis_data %>%
    filter(speed == "3.0 m/s", group == "G1")
)

# 3.0 m/s - G2
model_3m_G2 <- lm(
  transfer_score ~ gaming_frequency +
    vr_experience +
    sports_participation,
  data = analysis_data %>%
    filter(speed == "3.0 m/s", group == "G2")
)


# ============================================================
# 11. VIEW REGRESSION RESULTS
# ============================================================

summary(model_2m_G1)
summary(model_2m_G2)
summary(model_3m_G1)
summary(model_3m_G2)


# Combined regression results table
regression_results <- bind_rows(
  tidy(model_2m_G1) %>% mutate(speed = "2.0 m/s", group = "G1"),
  tidy(model_2m_G2) %>% mutate(speed = "2.0 m/s", group = "G2"),
  tidy(model_3m_G1) %>% mutate(speed = "3.0 m/s", group = "G1"),
  tidy(model_3m_G2) %>% mutate(speed = "3.0 m/s", group = "G2")
)

regression_results


# ============================================================
# 12. GRAPH SETTINGS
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
    plot.title = element_text(
      size = 14,
      face = "bold"
    )
  )


# ============================================================
# 13. GRAPH FUNCTION
#     Both groups shown together
#     Separate linear regression lines by group
#     Confidence intervals
#     Dashed LOESS curves
# ============================================================

make_graph <- function(data, predictor, predictor_label, speed_value) {
  
  ggplot(
    data,
    aes(
      x = .data[[predictor]],
      y = transfer_score,
      color = group
    )
  ) +
    
    geom_point(
      size = 2.5,
      alpha = 0.75
    ) +
    
    # Linear regression lines with confidence intervals
    geom_smooth(
      aes(fill = group),
      method = "lm",
      formula = y ~ x,
      se = TRUE,
      alpha = 0.15,
      linewidth = 1,
      show.legend = FALSE
    ) +
    
    # LOESS curves (dashed)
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
        "vs Transfer Score -",
        speed_value
      ),
      x = predictor_label,
      y = "Transfer Score (Training 2 - Training 1)"
    ) +
    
    graph_theme
}


# ============================================================
# 14. CREATE SIX GRAPHS
# ============================================================

# ----------------------------
# 2.0 m/s
# ----------------------------

data_2m <- analysis_data %>%
  filter(speed == "2.0 m/s")

graph_2m_gaming <- make_graph(
  data_2m,
  "gaming_frequency",
  "Gaming Frequency",
  "2.0 m/s"
)

graph_2m_vr <- make_graph(
  data_2m,
  "vr_experience",
  "VR Experience",
  "2.0 m/s"
)

graph_2m_sports <- make_graph(
  data_2m,
  "sports_participation",
  "Sports Participation",
  "2.0 m/s"
)


# ----------------------------
# 3.0 m/s
# ----------------------------

data_3m <- analysis_data %>%
  filter(speed == "3.0 m/s")

graph_3m_gaming <- make_graph(
  data_3m,
  "gaming_frequency",
  "Gaming Frequency",
  "3.0 m/s"
)

graph_3m_vr <- make_graph(
  data_3m,
  "vr_experience",
  "VR Experience",
  "3.0 m/s"
)

graph_3m_sports <- make_graph(
  data_3m,
  "sports_participation",
  "Sports Participation",
  "3.0 m/s"
)


# ============================================================
# 15. DISPLAY THE SIX GRAPHS
# ============================================================

graph_2m_gaming
graph_2m_vr
graph_2m_sports

graph_3m_gaming
graph_3m_vr
graph_3m_sports


# ============================================================
# 16. EXTRA FOR COUNTING
# ============================================================

analysis_data %>%
  group_by(speed, group) %>%
  summarise(
    total_participants = n_distinct(participant_base_id),
    .groups = "drop"
  ) %>%
  arrange(speed, group)

#or for counting in each level
# ============================================================
# COUNT PARTICIPANTS FOR EACH QUESTIONNAIRE SCORE (0-4)
# SEPARATELY FOR G1 AND G2
# ============================================================

# GAMING FREQUENCY
gaming_counts <- analysis_data %>%
  group_by(speed, group, gaming_frequency) %>%
  summarise(n = n(), .groups = "drop") %>%
  complete(
    speed,
    group,
    gaming_frequency = 0:4,
    fill = list(n = 0)
  ) %>%
  arrange(speed, group, gaming_frequency)

gaming_counts


# VR EXPERIENCE
vr_counts <- analysis_data %>%
  group_by(speed, group, vr_experience) %>%
  summarise(n = n(), .groups = "drop") %>%
  complete(
    speed,
    group,
    vr_experience = 0:4,
    fill = list(n = 0)
  ) %>%
  arrange(speed, group, vr_experience)

vr_counts


# SPORTS PARTICIPATION
sports_counts <- analysis_data %>%
  group_by(speed, group, sports_participation) %>%
  summarise(n = n(), .groups = "drop") %>%
  complete(
    speed,
    group,
    sports_participation = 0:4,
    fill = list(n = 0)
  ) %>%
  arrange(speed, group, sports_participation)

sports_counts