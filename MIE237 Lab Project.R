# ============================================================
# MIE237 Analysis Script
# ONLY package used: tidyverse
# NWN = No White Noise
# WN  = White Noise
# ============================================================
install.packages("tidyverse")
library(tidyverse)

dat <- read.csv("MIE237 - Participant Data (2).csv", header = FALSE, stringsAsFactors = FALSE)

colnames(dat) <- c(
  "Blank",
  "ParticipantNumber",
  "ID",
  "Date",
  "Timestamp",
  "Familiarity",
  "Caffeine",
  "WPM_15",
  "ACC_15",
  "WPM_30",
  "ACC_30",
  "WPM_60",
  "ACC_60",
  "Sound"
)

# Drop blank column and clean types
dat <- dat %>%
  select(-Blank) %>%
  mutate(
    ParticipantNumber = as.character(ParticipantNumber),
    ID = as.character(ID),
    Date = as.character(Date),
    Timestamp = as.character(Timestamp),
    Familiarity = as.numeric(Familiarity),
    Caffeine = as.character(Caffeine),
    WPM_15 = as.numeric(WPM_15),
    ACC_15 = as.numeric(ACC_15),
    WPM_30 = as.numeric(WPM_30),
    ACC_30 = as.numeric(ACC_30),
    WPM_60 = as.numeric(WPM_60),
    ACC_60 = as.numeric(ACC_60),
    Sound = factor(Sound, levels = c("NWN", "WN"),
                   labels = c("No White Noise", "White Noise"))
  )


required_cols <- c("ID", "Sound", "WPM_15", "ACC_15", "WPM_30", "ACC_30", "WPM_60", "ACC_60")

dat_flagged <- dat %>%
  mutate(has_missing = if_any(all_of(required_cols), is.na))

excluded_rows <- dat_flagged %>% filter(has_missing)
excluded_ids <- unique(excluded_rows$ID)

clean_dat <- dat_flagged %>%
  filter(!ID %in% excluded_ids) %>%
  select(-has_missing)

cat("=====================================\n")
cat("SAMPLE SUMMARY\n")
cat("=====================================\n")
cat("Rows before exclusions:", nrow(dat), "\n")
cat("Participants before exclusions:", n_distinct(dat$ID), "\n")
cat("Excluded rows:", nrow(excluded_rows), "\n")
cat("Excluded participant IDs:", ifelse(length(excluded_ids) == 0, "None", paste(excluded_ids, collapse = ", ")), "\n")
cat("Rows after exclusions:", nrow(clean_dat), "\n")
cat("Final participant N:", n_distinct(clean_dat$ID), "\n\n")

participant_summary <- clean_dat %>%
  group_by(ID) %>%
  summarise(
    ParticipantNumber = first(ParticipantNumber),
    Familiarity = first(Familiarity),
    Caffeine_NWN = first(Caffeine[Sound == "No White Noise"]),
    Caffeine_WN  = first(Caffeine[Sound == "White Noise"]),
    .groups = "drop"
  )

cat("=====================================\n")
cat("PARTICIPANT DATA SUMMARY\n")
cat("=====================================\n")
print(participant_summary)

participant_descriptives <- clean_dat %>%
  summarise(
    final_N = n_distinct(ID),
    familiarity_mean = mean(Familiarity, na.rm = TRUE),
    familiarity_sd = sd(Familiarity, na.rm = TRUE),
    familiarity_min = min(Familiarity, na.rm = TRUE),
    familiarity_max = max(Familiarity, na.rm = TRUE),
    caffeine_yes_rows = sum(Caffeine == "Yes", na.rm = TRUE),
    caffeine_no_rows = sum(Caffeine == "No", na.rm = TRUE)
  )

cat("\nParticipant descriptive summary:\n")
print(participant_descriptives)

long_dat <- clean_dat %>%
  pivot_longer(
    cols = c(WPM_15, ACC_15, WPM_30, ACC_30, WPM_60, ACC_60),
    names_to = c("Measure", "Duration"),
    names_sep = "_",
    values_to = "Value"
  ) %>%
  mutate(
    Measure = recode(Measure, WPM = "WPM", ACC = "Accuracy"),
    Duration = factor(Duration, levels = c("15", "30", "60"),
                      labels = c("15s", "30s", "60s"))
  )

# ------------------------------------------------------------
# Descriptive statistics


descriptive_stats <- long_dat %>%
  group_by(Measure, Sound, Duration) %>%
  summarise(
    n = n(),
    mean = round(mean(Value, na.rm = TRUE), 2),
    sd = round(sd(Value, na.rm = TRUE), 2),
    min = round(min(Value, na.rm = TRUE), 2),
    max = round(max(Value, na.rm = TRUE), 2),
    .groups = "drop"
  ) %>%
  arrange(Measure, Sound, Duration)

# Split into separate tables (MUCH cleaner)
wpm_table <- descriptive_stats %>% filter(Measure == "WPM")
accuracy_table <- descriptive_stats %>% filter(Measure == "Accuracy")

View(descriptive_stats)
View(wpm_table)
View(accuracy_table)

# Also print nicely in console
cat("\n================ WPM TABLE ================\n")
print(wpm_table, n = Inf)

cat("\n================ ACCURACY TABLE ================\n")
print(accuracy_table, n = Inf)

# ------------------------------------------------------------
#Interaction plots
# ------------------------------------------------------------
plot_summary <- long_dat %>%
  group_by(Measure, Sound, Duration) %>%
  summarise(
    mean = mean(Value, na.rm = TRUE),
    se = sd(Value, na.rm = TRUE) / sqrt(n()),
    .groups = "drop"
  )

# WPM interaction plot
ggplot(plot_summary %>% filter(Measure == "WPM"),
       aes(x = Duration, y = mean, group = Sound, color = Sound)) +
  geom_line(linewidth = 1) +
  geom_point(size = 3) +
  geom_errorbar(aes(ymin = mean - se, ymax = mean + se), width = 0.08) +
  labs(
    title = "Interaction Plot: WPM by Duration and Sound",
    x = "Duration",
    y = "Mean WPM",
    color = "Sound"
  ) +
  theme_minimal()

# Accuracy interaction plot
ggplot(plot_summary %>% filter(Measure == "Accuracy"),
       aes(x = Duration, y = mean, group = Sound, color = Sound)) +
  geom_line(linewidth = 1) +
  geom_point(size = 3) +
  geom_errorbar(aes(ymin = mean - se, ymax = mean + se), width = 0.08) +
  labs(
    title = "Interaction Plot: Accuracy by Duration and Sound",
    x = "Duration",
    y = "Mean Accuracy",
    color = "Sound"
  ) +
  theme_minimal()

# ------------------------------------------------------------
# Violin + boxplots
# ------------------------------------------------------------
long_dat <- long_dat %>%
  mutate(
    Condition = paste(Duration, Sound, sep = " - ")
  )

# Set condition order explicitly
long_dat$Condition <- factor(
  long_dat$Condition,
  levels = c(
    "15s - No White Noise",
    "30s - No White Noise",
    "60s - No White Noise",
    "15s - White Noise",
    "30s - White Noise",
    "60s - White Noise"
  )
)

# -------------------------
# WPM by Condition
# -------------------------
ggplot(
  long_dat %>% filter(Measure == "WPM"),
  aes(x = Condition, y = Value, fill = Sound)
) +
  geom_violin(trim = FALSE, alpha = 0.6) +
  geom_boxplot(width = 0.15, outlier.shape = NA) +
  labs(
    title = "WPM by Condition",
    x = "Condition",
    y = "Words Per Minute"
  ) +
  theme_minimal() +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1)
  )

# -------------------------
# Accuracy by Condition
# -------------------------
ggplot(
  long_dat %>% filter(Measure == "Accuracy"),
  aes(x = Condition, y = Value, fill = Sound)
) +
  geom_violin(trim = FALSE, alpha = 0.6) +
  geom_boxplot(width = 0.15, outlier.shape = NA) +
  labs(
    title = "Accuracy by Condition",
    x = "Condition",
    y = "Accuracy (%)"
  ) +
  theme_minimal() +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1)
  )
# ------------------------------------------------------------
#Repeated-measures ANOVA for WPM
# ------------------------------------------------------------
wpm_long <- long_dat %>%
  filter(Measure == "WPM") %>%
  mutate(
    ID = factor(ID),
    Sound = factor(Sound),
    Duration = factor(Duration)
  )

anova_wpm <- aov(Value ~ Sound * Duration + Error(ID / (Sound * Duration)), data = wpm_long)

cat("\n=====================================\n")
cat("ANOVA: WPM\n")
cat("=====================================\n")
print(summary(anova_wpm))

# ------------------------------------------------------------
# Repeated-measures ANOVA for Accuracy
acc_long <- long_dat %>%
  filter(Measure == "Accuracy") %>%
  mutate(
    ID = factor(ID),
    Sound = factor(Sound),
    Duration = factor(Duration)
  )

anova_acc <- aov(Value ~ Sound * Duration + Error(ID / (Sound * Duration)), data = acc_long)

cat("\n=====================================\n")
cat("ANOVA: ACCURACY\n")
cat("=====================================\n")
print(summary(anova_acc))

# ------------------------------------------------------------
# Report ANOVA results

report_rm_anova <- function(aov_obj, dv_name, alpha = 0.05) {
  
  sum_obj <- summary(aov_obj)
  
  cat("\n=====================================\n")
  cat("REPORT FOR", dv_name, "\n")
  cat("=====================================\n")
  
  # Sound
  sound_tab <- sum_obj[["Error: ID:Sound"]][[1]]
  sound_F <- sound_tab["Sound", "F value"]
  sound_p <- sound_tab["Sound", "Pr(>F)"]
  sound_decision <- ifelse(sound_p < alpha, "Reject null hypothesis", "Fail to reject null hypothesis")
  
  cat("Main effect of Sound:\n")
  cat("F =", round(sound_F, 3), "\n")
  cat("p =", round(sound_p, 4), "\n")
  cat("Decision:", sound_decision, "\n\n")
  
  # Duration
  duration_tab <- sum_obj[["Error: ID:Duration"]][[1]]
  duration_F <- duration_tab["Duration", "F value"]
  duration_p <- duration_tab["Duration", "Pr(>F)"]
  duration_decision <- ifelse(duration_p < alpha, "Reject null hypothesis", "Fail to reject null hypothesis")
  
  cat("Main effect of Duration:\n")
  cat("F =", round(duration_F, 3), "\n")
  cat("p =", round(duration_p, 4), "\n")
  cat("Decision:", duration_decision, "\n\n")
  
  # Interaction
  interaction_tab <- sum_obj[["Error: ID:Sound:Duration"]][[1]]
  interaction_F <- interaction_tab["Sound:Duration", "F value"]
  interaction_p <- interaction_tab["Sound:Duration", "Pr(>F)"]
  interaction_decision <- ifelse(interaction_p < alpha, "Reject null hypothesis", "Fail to reject null hypothesis")
  
  cat("Interaction effect of Sound × Duration:\n")
  cat("F =", round(interaction_F, 3), "\n")
  cat("p =", round(interaction_p, 4), "\n")
  cat("Decision:", interaction_decision, "\n\n")
}

report_rm_anova(anova_wpm, "WPM")
report_rm_anova(anova_acc, "Accuracy")

# ------------------------------------------------------------
# Make clean ANOVA tables
# ------------------------------------------------------------

make_rm_anova_table_with_residuals <- function(aov_obj) {
  
  s <- summary(aov_obj)
  
  # ---------- Sound ----------
  sound_tab <- s[["Error: ID:Sound"]][[1]]
  sound_effect <- tibble(
    Term = "Sound",
    Df = sound_tab["Sound", "Df"],
    Sum_Sq = sound_tab["Sound", "Sum Sq"],
    Mean_Sq = sound_tab["Sound", "Mean Sq"],
    F_value = sound_tab["Sound", "F value"],
    P_value = sound_tab["Sound", "Pr(>F)"]
  )
  
  sound_resid <- tibble(
    Term = "Residuals (Sound)",
    Df = sound_tab["Residuals", "Df"],
    Sum_Sq = sound_tab["Residuals", "Sum Sq"],
    Mean_Sq = sound_tab["Residuals", "Mean Sq"],
    F_value = NA_real_,
    P_value = NA_real_
  )
  
  # ---------- Duration ----------
  duration_tab <- s[["Error: ID:Duration"]][[1]]
  duration_effect <- tibble(
    Term = "Duration",
    Df = duration_tab["Duration", "Df"],
    Sum_Sq = duration_tab["Duration", "Sum Sq"],
    Mean_Sq = duration_tab["Duration", "Mean Sq"],
    F_value = duration_tab["Duration", "F value"],
    P_value = duration_tab["Duration", "Pr(>F)"]
  )
  
  duration_resid <- tibble(
    Term = "Residuals (Duration)",
    Df = duration_tab["Residuals", "Df"],
    Sum_Sq = duration_tab["Residuals", "Sum Sq"],
    Mean_Sq = duration_tab["Residuals", "Mean Sq"],
    F_value = NA_real_,
    P_value = NA_real_
  )
  
  # ---------- Interaction ----------
  interaction_tab <- s[["Error: ID:Sound:Duration"]][[1]]
  interaction_effect <- tibble(
    Term = "Sound:Duration",
    Df = interaction_tab["Sound:Duration", "Df"],
    Sum_Sq = interaction_tab["Sound:Duration", "Sum Sq"],
    Mean_Sq = interaction_tab["Sound:Duration", "Mean Sq"],
    F_value = interaction_tab["Sound:Duration", "F value"],
    P_value = interaction_tab["Sound:Duration", "Pr(>F)"]
  )
  
  interaction_resid <- tibble(
    Term = "Residuals (Sound:Duration)",
    Df = interaction_tab["Residuals", "Df"],
    Sum_Sq = interaction_tab["Residuals", "Sum Sq"],
    Mean_Sq = interaction_tab["Residuals", "Mean Sq"],
    F_value = NA_real_,
    P_value = NA_real_
  )
  
  out <- bind_rows(
    sound_effect, sound_resid,
    duration_effect, duration_resid,
    interaction_effect, interaction_resid
  ) %>%
    mutate(
      Sum_Sq = round(Sum_Sq, 4),
      Mean_Sq = round(Mean_Sq, 4),
      F_value = ifelse(is.na(F_value), NA, round(F_value, 4)),
      P_value = ifelse(is.na(P_value), NA, round(P_value, 6)),
      Significance = case_when(
        is.na(P_value) ~ "",
        P_value < 0.001 ~ "***",
        P_value < 0.01 ~ "**",
        P_value < 0.05 ~ "*",
        P_value < 0.1 ~ ".",
        TRUE ~ ""
      )
    )
  
  return(out)
}

# Create tables
anova_table_wpm <- make_rm_anova_table_with_residuals(anova_wpm)
anova_table_acc <- make_rm_anova_table_with_residuals(anova_acc)

# Rename columns for nicer display
anova_table_wpm_display <- anova_table_wpm %>%
  rename(
    `Sum Sq` = Sum_Sq,
    `Mean Sq` = Mean_Sq,
    `F value` = F_value,
    `Pr(>F)` = P_value
  )

anova_table_acc_display <- anova_table_acc %>%
  rename(
    `Sum Sq` = Sum_Sq,
    `Mean Sq` = Mean_Sq,
    `F value` = F_value,
    `Pr(>F)` = P_value
  )

# View as proper tables
View(anova_table_wpm_display)
View(anova_table_acc_display)

# Print safely in console
cat("\n================ ANOVA TABLE: WPM ================\n")
anova_table_wpm_display %>% print(n = Inf)

cat("\n================ ANOVA TABLE: ACCURACY ================\n")
anova_table_acc_display %>% print(n = Inf)

#ASSUMPTION CHECKS / DIAGNOSTIC PLOTS (FULL SIZE)
# Each plot shown separately for clarity


# Companion models for diagnostics
lm_wpm <- lm(Value ~ Sound * Duration + ID, data = wpm_long)
lm_acc <- lm(Value ~ Sound * Duration + ID, data = acc_long)

# Reset layout (important)
par(mfrow = c(1, 1))

# =========================
# WPM DIAGNOSTICS
# =========================

# Residuals vs Fitted
plot(
  lm_wpm$fitted.values,
  resid(lm_wpm),
  main = "WPM: Residuals vs Fitted",
  xlab = "Fitted Values",
  ylab = "Residuals"
)
abline(h = 0, lty = 2)

# Q-Q Plot
qqnorm(
  resid(lm_wpm),
  main = "WPM: Normal Q-Q Plot"
)
qqline(resid(lm_wpm), lty = 2)

# Histogram
hist(
  resid(lm_wpm),
  main = "WPM: Histogram of Residuals",
  xlab = "Residuals"
)

# Boxplot
boxplot(
  resid(lm_wpm),
  main = "WPM: Boxplot of Residuals",
  ylab = "Residuals"
)

# =========================
# ACCURACY DIAGNOSTICS
# =========================

# Residuals vs Fitted
plot(
  lm_acc$fitted.values,
  resid(lm_acc),
  main = "Accuracy: Residuals vs Fitted",
  xlab = "Fitted Values",
  ylab = "Residuals"
)
abline(h = 0, lty = 2)

# Q-Q Plot
qqnorm(
  resid(lm_acc),
  main = "Accuracy: Normal Q-Q Plot"
)
qqline(resid(lm_acc), lty = 2)

# Histogram
hist(
  resid(lm_acc),
  main = "Accuracy: Histogram of Residuals",
  xlab = "Residuals"
)

# Boxplot
boxplot(
  resid(lm_acc),
  main = "Accuracy: Boxplot of Residuals",
  ylab = "Residuals"
)

# SPEED–ACCURACY SCATTER PLOT (colored by condition)

plot_data <- long_dat %>%
  mutate(
    Condition = paste(Duration, Sound, sep = " - ")
  ) %>%
  select(ID, Duration, Sound, Condition, Measure, Value) %>%
  pivot_wider(
    names_from = Measure,
    values_from = Value
  )

# Scatter plot
ggplot(plot_data, aes(x = WPM, y = Accuracy, color = Condition)) +
  geom_point(size = 3) +
  labs(
    title = "Speed vs Accuracy by Condition",
    x = "Words Per Minute (WPM)",
    y = "Accuracy (%)",
    color = "Condition"
  ) +
  theme_minimal()