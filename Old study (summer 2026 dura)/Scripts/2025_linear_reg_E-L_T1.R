
# ============================================================
# EARLY vs LATE TRAINING 1 ANALYSIS
# Change score = Late Training 1 - Early Training 1
#
# Targets: L60, L30, R30, R60
# Speeds: 2.0 m/s and 3.0 m/s
# Groups G1 and G2 combined
#
# 8 MULTIPLE REGRESSION MODELS:
#   4 targets x 2 speeds
#
# 6 GRAPHS:
#   3 predictors x 2 speeds
#   Each graph shows all 4 targets
# ============================================================


# ============================================================
# 0. LOAD DATA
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
# 1. LIBRARIES
# ============================================================

library(dplyr)
library(tidyr)
library(ggplot2)
library(broom)
library(performance)


# ============================================================
# 2. DEFINE OUTCOME, QUESTIONNAIRE COLUMNS, AND COLORS
# ============================================================

outcome_col <- "flip_min_distance_mPCA_mean_bc"

gaming_col <- "How.often.do.you.play.video.games."

vr_col <- "How.often.do.you.use.virtual.augmented.reality.devices...Choose.the.lowest.number.that.applies."

sports_col <- "How.often.do.you.play.recreational.or.professional.sports...Choose.the.lowest.number.that.applies."


# Target colors
target_colors <- c(
  "L60" = "darkgreen",
  "L30" = "#ff4500",
  "R30" = "#1f00df",
  "R60" = "#ff0404"
)


# ============================================================
# 3. QUESTIONNAIRE CLEANING FUNCTION
# ============================================================

convert_frequency <- function(x) {
  
  x <- tolower(trimws(as.character(x)))
  
  case_when(
    is.na(x) | x == "" ~ NA_real_,
    
    x == "never" ~ 0,
    
    grepl("once.*year|rarely", x) ~ 1,
    
    grepl("once.*month", x) ~ 2,
    
    grepl("once.*week", x) ~ 3,
    
    grepl(
      "multiple times.*week|twice.*week|many times.*week",
      x
    ) ~ 4,
    
    TRUE ~ NA_real_
  )
}


# ============================================================
# 4. CLEAN 2.0 m/s QUESTIONNAIRE
# ============================================================

questionnaire_2m_clean <- questionnaire_2m %>%
  transmute(
    participant_base_id = as.character(ppid_full),
    
    gaming_frequency = convert_frequency(
      .data[[gaming_col]]
    ),
    
    vr_experience = convert_frequency(
      .data[[vr_col]]
    ),
    
    sports_participation = convert_frequency(
      .data[[sports_col]]
    ),
    
    speed = "2.0 m/s"
  )


# ============================================================
# 5. CLEAN 3.0 m/s QUESTIONNAIRE
# ============================================================

questionnaire_3m_clean <- questionnaire_3m %>%
  transmute(
    participant_base_id = as.character(ppid_full),
    
    gaming_frequency = convert_frequency(
      .data[[gaming_col]]
    ),
    
    vr_experience = convert_frequency(
      .data[[vr_col]]
    ),
    
    sports_participation = convert_frequency(
      .data[[sports_col]]
    ),
    
    speed = "3.0 m/s"
  )


# ============================================================
# 6. COMBINE QUESTIONNAIRE DATA
# ============================================================

old_questionnaire <- bind_rows(
  questionnaire_2m_clean,
  questionnaire_3m_clean
)


# Check questionnaire data
head(old_questionnaire)

summary(old_questionnaire)


# ============================================================
# 7. PREPARE EXPERIMENTAL DATA
# ============================================================

old_data_clean <- old_data %>%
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
    
    target_x_label = trimws(
      as.character(target_x_label)
    )
  )


# Check speed and target labels
old_data_clean %>%
  count(speed, target_x_label)


# ============================================================
# 8. CALCULATE EARLY TRAINING 1
#
# Mean of first 2 valid trials for each:
# participant x speed x target
# ============================================================

early_training_1_target <- old_data_clean %>%
  filter(
    phase == "training_1",
    !is.na(.data[[outcome_col]]),
    !is.na(phase_trial_num),
    !is.na(target_x_label)
  ) %>%
  group_by(
    ppid_full,
    participant_base_id,
    speed,
    target_x_label
  ) %>%
  arrange(
    phase_trial_num,
    .by_group = TRUE
  ) %>%
  slice_head(n = 2) %>%
  summarise(
    early_training_1 = mean(
      .data[[outcome_col]],
      na.rm = TRUE
    ),
    n_early_trials = n(),
    .groups = "drop"
  )


# ============================================================
# 9. CALCULATE LATE TRAINING 1
#
# Mean of last 2 valid trials for each:
# participant x speed x target
# ============================================================

late_training_1_target <- old_data_clean %>%
  filter(
    phase == "training_1",
    !is.na(.data[[outcome_col]]),
    !is.na(phase_trial_num),
    !is.na(target_x_label)
  ) %>%
  group_by(
    ppid_full,
    participant_base_id,
    speed,
    target_x_label
  ) %>%
  arrange(
    phase_trial_num,
    .by_group = TRUE
  ) %>%
  slice_tail(n = 2) %>%
  summarise(
    late_training_1 = mean(
      .data[[outcome_col]],
      na.rm = TRUE
    ),
    n_late_trials = n(),
    .groups = "drop"
  )


# ============================================================
# 10. CALCULATE CHANGE SCORE
#
# Change = Late Training 1 - Early Training 1
# Calculated separately for each target
# ============================================================

training_1_target_change <- early_training_1_target %>%
  inner_join(
    late_training_1_target,
    by = c(
      "ppid_full",
      "participant_base_id",
      "speed",
      "target_x_label"
    )
  ) %>%
  mutate(
    change_score = late_training_1 - early_training_1
  )


# Inspect change scores
head(training_1_target_change)


# Number of observations per speed and target
training_1_target_change %>%
  count(speed, target_x_label)


# ============================================================
# 11. MERGE WITH QUESTIONNAIRE DATA
# ============================================================

analysis_data_target <- training_1_target_change %>%
  left_join(
    old_questionnaire,
    by = c(
      "participant_base_id",
      "speed"
    )
  ) %>%
  filter(
    !is.na(speed),
    target_x_label %in% names(target_colors)
  )


# Inspect final analysis dataset
head(analysis_data_target)


# Check number of observations per speed and target
analysis_data_target %>%
  count(speed, target_x_label)


# ============================================================
# 12. MULTIPLE REGRESSION MODELS
#
# 8 models:
# 4 targets x 2 speeds
#
# Predictors:
# Gaming frequency
# VR experience
# Sports participation
# ============================================================


# ----------------------------
# 2.0 m/s
# ----------------------------

model_2m_L60 <- lm(
  change_score ~
    gaming_frequency +
    vr_experience +
    sports_participation,
  data = analysis_data_target %>%
    filter(
      speed == "2.0 m/s",
      target_x_label == "L60"
    )
)

model_2m_L30 <- lm(
  change_score ~
    gaming_frequency +
    vr_experience +
    sports_participation,
  data = analysis_data_target %>%
    filter(
      speed == "2.0 m/s",
      target_x_label == "L30"
    )
)

model_2m_R30 <- lm(
  change_score ~
    gaming_frequency +
    vr_experience +
    sports_participation,
  data = analysis_data_target %>%
    filter(
      speed == "2.0 m/s",
      target_x_label == "R30"
    )
)

model_2m_R60 <- lm(
  change_score ~
    gaming_frequency +
    vr_experience +
    sports_participation,
  data = analysis_data_target %>%
    filter(
      speed == "2.0 m/s",
      target_x_label == "R60"
    )
)


# ----------------------------
# 3.0 m/s
# ----------------------------

model_3m_L60 <- lm(
  change_score ~
    gaming_frequency +
    vr_experience +
    sports_participation,
  data = analysis_data_target %>%
    filter(
      speed == "3.0 m/s",
      target_x_label == "L60"
    )
)

model_3m_L30 <- lm(
  change_score ~
    gaming_frequency +
    vr_experience +
    sports_participation,
  data = analysis_data_target %>%
    filter(
      speed == "3.0 m/s",
      target_x_label == "L30"
    )
)

model_3m_R30 <- lm(
  change_score ~
    gaming_frequency +
    vr_experience +
    sports_participation,
  data = analysis_data_target %>%
    filter(
      speed == "3.0 m/s",
      target_x_label == "R30"
    )
)

model_3m_R60 <- lm(
  change_score ~
    gaming_frequency +
    vr_experience +
    sports_participation,
  data = analysis_data_target %>%
    filter(
      speed == "3.0 m/s",
      target_x_label == "R60"
    )
)


# ============================================================
# 13. MODEL SUMMARIES
# ============================================================

summary(model_2m_L60)
summary(model_2m_L30)
summary(model_2m_R30)
summary(model_2m_R60)

summary(model_3m_L60)
summary(model_3m_L30)
summary(model_3m_R30)
summary(model_3m_R60)


# ============================================================
# 14. COLLECT ALL MODEL RESULTS
# ============================================================

models_target <- list(
  "2.0 m/s - L60" = model_2m_L60,
  "2.0 m/s - L30" = model_2m_L30,
  "2.0 m/s - R30" = model_2m_R30,
  "2.0 m/s - R60" = model_2m_R60,
  
  "3.0 m/s - L60" = model_3m_L60,
  "3.0 m/s - L30" = model_3m_L30,
  "3.0 m/s - R30" = model_3m_R30,
  "3.0 m/s - R60" = model_3m_R60
)


# Regression coefficients, p-values, confidence intervals
all_model_results <- bind_rows(
  lapply(names(models_target), function(model_name) {
    
    tidy(
      models_target[[model_name]],
      conf.int = TRUE
    ) %>%
      mutate(
        model = model_name
      )
    
  })
)


# Display coefficient results
all_model_results


# ============================================================
# 15. COLLECT MODEL FIT STATISTICS
# ============================================================

model_fit_results <- bind_rows(
  lapply(names(models_target), function(model_name) {
    
    glance(
      models_target[[model_name]]
    ) %>%
      mutate(
        model = model_name
      )
    
  })
)


# Display model fit results
model_fit_results


# ============================================================
# 16. GRAPH THEME
# ============================================================

graph_theme <- theme_classic() +
  theme(
    legend.position = "right",
    text = element_text(size = 12),
    axis.title = element_text(size = 12),
    plot.title = element_text(
      size = 14,
      face = "bold"
    )
  )


# ============================================================
# 17. GRAPH FUNCTION
#
# Creates one graph for:
#   one speed
#   one questionnaire predictor
#
# Each graph includes all 4 targets
# ============================================================

make_target_graph <- function(
    data,
    predictor,
    predictor_label,
    speed_value
) {
  
  plot_data <- data %>%
    filter(
      speed == speed_value,
      !is.na(.data[[predictor]]),
      !is.na(change_score),
      target_x_label %in% names(target_colors)
    )
  
  ggplot(
    plot_data,
    aes(
      x = .data[[predictor]],
      y = change_score,
      color = target_x_label
    )
  ) +
    
    # Data points
    geom_point(
      size = 2.5,
      alpha = 0.75
    ) +
    
    # Linear regression lines with confidence intervals
    geom_smooth(
      aes(fill = target_x_label),
      method = "lm",
      formula = y ~ x,
      se = TRUE,
      alpha = 0.15,
      linewidth = 1,
      show.legend = FALSE
    ) +
    
    # LOESS trend lines (dashed)
    geom_smooth(
      method = "loess",
      formula = y ~ x,
      se = FALSE,
      linetype = "dashed",
      linewidth = 0.9,
      show.legend = FALSE
    ) +
    
    # Target colors
    scale_color_manual(
      values = target_colors,
      name = "Target"
    ) +
    
    scale_fill_manual(
      values = target_colors
    ) +
    
    labs(
      title = paste(
        predictor_label,
        "vs Late-Early Training 1 Change -",
        speed_value
      ),
      x = predictor_label,
      y = "Change score (Late T1 - Early T1)"
    ) +
    
    graph_theme
}


# ============================================================
# 18. CREATE 2.0 m/s GRAPHS
# ============================================================


# Gaming frequency
graph_2m_gaming <- make_target_graph(
  data = analysis_data_target,
  predictor = "gaming_frequency",
  predictor_label = "Gaming frequency",
  speed_value = "2.0 m/s"
)


# VR experience
graph_2m_vr <- make_target_graph(
  data = analysis_data_target,
  predictor = "vr_experience",
  predictor_label = "VR experience",
  speed_value = "2.0 m/s"
)


# Sports participation
graph_2m_sports <- make_target_graph(
  data = analysis_data_target,
  predictor = "sports_participation",
  predictor_label = "Sports participation",
  speed_value = "2.0 m/s"
)


# ============================================================
# 19. CREATE 3.0 m/s GRAPHS
# ============================================================


# Gaming frequency
graph_3m_gaming <- make_target_graph(
  data = analysis_data_target,
  predictor = "gaming_frequency",
  predictor_label = "Gaming frequency",
  speed_value = "3.0 m/s"
)


# VR experience
graph_3m_vr <- make_target_graph(
  data = analysis_data_target,
  predictor = "vr_experience",
  predictor_label = "VR experience",
  speed_value = "3.0 m/s"
)


# Sports participation
graph_3m_sports <- make_target_graph(
  data = analysis_data_target,
  predictor = "sports_participation",
  predictor_label = "Sports participation",
  speed_value = "3.0 m/s"
)


# ============================================================
# 20. DISPLAY ALL 6 GRAPHS
# ============================================================


# 2.0 m/s
graph_2m_gaming
graph_2m_vr
graph_2m_sports


# 3.0 m/s
graph_3m_gaming
graph_3m_vr
graph_3m_sports


# ============================================================
# 21. OPTIONAL: CHECK REGRESSION ASSUMPTIONS
# ============================================================

check_model(model_2m_L60)
check_model(model_2m_L30)
check_model(model_2m_R30)
check_model(model_2m_R60)

check_model(model_3m_L60)
check_model(model_3m_L30)
check_model(model_3m_R30)
check_model(model_3m_R60)
