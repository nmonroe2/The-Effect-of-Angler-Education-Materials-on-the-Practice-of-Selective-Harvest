############################################################
# Replication code for:
# "The Effect of Angler Education Materials on the Practice
# of Selective Harvest: Evidence from a Survey Experiment"
# Purpose:
# This script reproduces the main analyses and figures reported
# in the manuscript using a deidentified version of the survey data.
#
# Required input:
#   data/Angling_Survey_deidentified.csv
#
# Notes for replicators:
# - The raw survey file is de-identified before public release.
# - Personally identifying fields, including respondent email addresses,
#   are not required for the analyses below.
# - This script uses relative file paths so that it can be run on any
#   computer after the replication folder is downloaded.
############################################################

############################################################
# 1. Load packages
############################################################

# The replication script assumes packages are already installed.
# If needed, install them once using:
# install.packages(c("tidyverse", "ggpubr", "broom"))

library(tidyverse)
library(ggpubr)
library(broom)

############################################################
# 2. Read and prepare survey data
############################################################

# Read in the deidentified Qualtrics survey data.
# The analysis is restricted to respondents who completed the survey.

data <- read.csv("Angling Survey Deidentified.csv")
data <- data[data$Finished == 1,]

# Recode the six experimental conditions into descriptive labels.
# These labels correspond to the treatment conditions described in
# the manuscript: a no-video control condition and five selective
# harvest video conditions that differ only in the speaker title.

treatment_levels <- c(
  "No Video",
  "No Title",
  "President, Tournament",
  "Biologist, DoNR",
  "Director, DoNR",
  "President, Alliance"
)

treatment_key <- tibble(
  treatment_raw = 1:6,
  treatment_label = c(
    "No Title",
    "President, Tournament",
    "Biologist, DoNR",
    "Director, DoNR",
    "President, Alliance",
    "No Video"
  )
)

# Recode outcome responses so that larger values indicate a greater
# likelihood of keeping the fish. This matches the interpretation used
# in the manuscript figures and regression models.

response_key <- c(
  "Would definitely release" = 1,
  "Would probably release" = 2,
  "Just as likely to keep or release" = 3,
  "Would probably keep" = 4,
  "Would definitely keep" = 5
)

outcome_vars <- c("lower", "upper", "diff_pref_lower", "diff_pref_upper")

data <- data %>%
  mutate(
    treatment_raw = as.integer(treatment),
    treatment = treatment_key$treatment_label[match(treatment_raw, treatment_key$treatment_raw)],
    treatment = factor(treatment, levels = treatment_levels)
  ) %>%
  mutate(
    across(
      all_of(outcome_vars),
      ~ as.numeric(response_key[as.character(.)])
    )
  )

# Construct a pooled treatment indicator for comparing respondents who
# saw any selective-harvest video to respondents in the no-video control
# condition.

data <- data %>%
  mutate(
    treated = if_else(treatment == "No Video", "No Video", "Any Video"),
    treated = factor(treated, levels = c("No Video", "Any Video"))
  )

############################################################
# 4. Recalculate covariates used in balance and subgroup checks
############################################################

# Age is entered either as a two-digit age or a four-digit birth year.
# Four-digit birth years are converted to age using the survey year.
# Values outside the expected range are coded as missing.

survey_year <- 2023

data <- data %>%
  mutate(
    age_chr = as.character(age),
    age_recalc = case_when(
      str_detect(age_chr, "^[0-9]{2}$") ~ as.numeric(age_chr),
      str_detect(age_chr, "^[0-9]{4}$") & as.numeric(age_chr) > 1900 & as.numeric(age_chr) < survey_year ~ survey_year - as.numeric(age_chr),
      TRUE ~ NA_real_
    ),
    sex_recalc = case_when(
      sex == "" ~ NA_real_,
      sex == "Female" ~ 1,
      !is.na(sex) ~ 0,
      TRUE ~ NA_real_
    )
  )

# Extract numeric values from self-reported fishing experience fields.
# Implausible values are set to missing.

data <- data %>%
  mutate(
    fish_day_recalc = str_extract(as.character(exp_days), "-?[0-9]+\\.?[0-9]*"),
    fish_day_recalc = as.numeric(fish_day_recalc),
    fish_day_recalc = if_else(fish_day_recalc > 365 | fish_day_recalc < 1, NA_real_, fish_day_recalc),

    fish_year_recalc = str_extract(as.character(exp_years_int), "-?[0-9]+\\.?[0-9]*"),
    fish_year_recalc = as.numeric(fish_year_recalc),
    fish_year_recalc = if_else(fish_year_recalc > age_recalc, NA_real_, fish_year_recalc),

    tourney_recalc = str_extract(as.character(tourneys), "-?[0-9]+\\.?[0-9]*"),
    tourney_recalc = as.numeric(tourney_recalc)
  )

############################################################
# 5. Treatment-check variables
############################################################

# The treatment check evaluates whether respondents correctly identified
# the organization and/or job title shown in the selective-harvest video.
# The no-video control group is assigned NA because these respondents did
# not receive a selective-harvest video.

data <- data %>%
  mutate(
    treatment_check_full = case_when(
      treatment == "No Title" ~ second_video_org == "None" & second_video_job == "None",
      treatment == "President, Tournament" ~ second_video_org == "National Organization for Regional Bass Tournaments (NORBT)" & second_video_job == "President",
      treatment == "Biologist, DoNR" ~ second_video_org == "Department of Natural Resources (DONR)" & second_video_job == "Fisheries Biologist",
      treatment == "Director, DoNR" ~ second_video_org == "Department of Natural Resources (DONR)" & second_video_job == "Director",
      treatment == "President, Alliance" ~ second_video_org == "Anglers' Alliance for Responsible Bass Fishing (AARBF)" & second_video_job == "President",
      treatment == "No Video" ~ NA,
      TRUE ~ FALSE
    ),
    treatment_check_org = case_when(
      treatment == "No Title" ~ second_video_org == "None",
      treatment == "President, Tournament" ~ second_video_org == "National Organization for Regional Bass Tournaments (NORBT)",
      treatment %in% c("Biologist, DoNR", "Director, DoNR") ~ second_video_org == "Department of Natural Resources (DONR)",
      treatment == "President, Alliance" ~ second_video_org == "Anglers' Alliance for Responsible Bass Fishing (AARBF)",
      treatment == "No Video" ~ NA,
      TRUE ~ FALSE
    ),
    treatment_check_job = case_when(
      treatment == "No Title" ~ second_video_job == "None",
      treatment == "President, Tournament" ~ second_video_job == "President",
      treatment == "Biologist, DoNR" ~ second_video_job == "Fisheries Biologist",
      treatment == "Director, DoNR" ~ second_video_job == "Director",
      treatment == "President, Alliance" ~ second_video_job == "President",
      treatment == "No Video" ~ NA,
      TRUE ~ FALSE
    ),
    across(
      c(treatment_check_full, treatment_check_org, treatment_check_job),
      ~ as.numeric(.)
    )
  )

# Save treatment-check summary rates by experimental condition.

treatment_check_summary <- data %>%
  group_by(treatment) %>%
  summarize(
    full_check_mean = mean(treatment_check_full, na.rm = TRUE),
    org_check_mean  = mean(treatment_check_org, na.rm = TRUE),
    job_check_mean  = mean(treatment_check_job, na.rm = TRUE),
    n = n(),
    .groups = "drop"
  )

############################################################
# 6. Regression models
############################################################

# These linear models estimate the relationship between the experimental
# treatment and each outcome. The first set compares any video treatment
# to the no-video control group. The second set disaggregates the five
# video treatment conditions by message source.

run_model_set <- function(rhs_variable) {
  map(
    outcome_vars,
    ~ lm(as.formula(paste(.x, "~", rhs_variable)), data = data)
  ) %>%
    set_names(outcome_vars)
}

models_pooled <- run_model_set("treated")
models_source <- run_model_set("treatment")

############################################################
# 7. Balance table
############################################################

# Balance checks summarize pretreatment respondent characteristics by
# experimental condition. These correspond to the manuscript discussion
# that random assignment produced similar covariate distributions across
# treatment groups.

balance_vars <- c(
  "age_recalc",
  "sex_recalc",
  "fish_day_recalc",
  "fish_year_recalc",
  "tourney_recalc"
)

balance_table <- data %>%
  select(treatment, all_of(balance_vars)) %>%
  pivot_longer(
    cols = all_of(balance_vars),
    names_to = "variable",
    values_to = "value"
  ) %>%
  group_by(treatment, variable) %>%
  summarize(
    n = sum(!is.na(value)),
    mean = mean(value, na.rm = TRUE),
    sd = sd(value, na.rm = TRUE),
    .groups = "drop"
  )

############################################################
# 8. Helper functions for figure construction
############################################################

# This function calculates the sample size, mean, standard deviation,
# standard error, and 95% confidence interval for one outcome variable
# within one or more grouping variables.

summary_ci <- function(df, outcome, group_vars, conf_interval = 0.95) {
  df %>%
    group_by(across(all_of(group_vars))) %>%
    summarize(
      n = sum(!is.na(.data[[outcome]])),
      mean = mean(.data[[outcome]], na.rm = TRUE),
      sd = sd(.data[[outcome]], na.rm = TRUE),
      se = sd / sqrt(n),
      ci = qt(conf_interval / 2 + 0.5, df = n - 1) * se,
      .groups = "drop"
    ) %>%
    rename(!!outcome := mean)
}

# Common titles for the four outcome scenarios.

outcome_titles <- c(
  lower = "At Your Favorite Fishery, Catch a Small Fish",
  upper = "At Your Favorite Fishery, Catch a Big Fish",
  diff_pref_lower = "At a Fishery Known for Small Fish, Catch a Small Fish",
  diff_pref_upper = "At a Fishery Known for Small Fish, Catch a Big Fish"
)

# Colorblind-safe palette used consistently across manuscript figures.

cb_palette <- c(
  "#999999", "#E69F00", "#56B4E9", "#009E73",
  "#F0E442", "#0072B2", "#D55E00", "#CC79A7"
)

readable_theme <- theme_minimal(base_size = 18) +
  theme(
    plot.title = element_text(size = 18, face = "bold", hjust = 0.5),
    axis.title = element_text(size = 16),
    axis.text = element_text(size = 14),
    axis.text.x = element_text(angle = 30, hjust = 1),
    legend.position = "none",
    plot.margin = margin(10, 10, 10, 10)
  )

make_bar_plot <- function(df, outcome, group_var, x_label) {
  plot_data <- summary_ci(df, outcome = outcome, group_vars = group_var)

  ggplot(plot_data, aes(x = .data[[group_var]], y = .data[[outcome]], fill = .data[[group_var]])) +
    geom_col() +
    geom_errorbar(
      aes(ymin = .data[[outcome]] - ci, ymax = .data[[outcome]] + ci),
      linewidth = 0.7,
      width = 0.2
    ) +
    scale_fill_manual(values = cb_palette) +
    expand_limits(y = c(0, 3.5)) +
    scale_y_continuous(
      name = "Likelihood of Keeping the Fish",
      breaks = seq(0, 3.5, by = 0.5)
    ) +
    labs(title = outcome_titles[[outcome]], x = x_label) +
    readable_theme
}

make_four_panel_figure <- function(df, group_var, x_label, output_file, width = 18, height = 14) {
  plots <- map(outcome_vars, ~ make_bar_plot(df, outcome = .x, group_var = group_var, x_label = x_label))
  
  figure <- ggarrange(
    plots[[1]], plots[[2]], plots[[3]], plots[[4]],
    ncol = 2,
    nrow = 2
  )
  
  return(figure)
}

fig <- make_four_panel_figure(
  df = data,
  group_var = "treatment",
  x_label = "Treatment",
  output_file = "four_panel_figure.png"
)

print(fig)

# Figure: Mean likelihood of keeping the fish by message-source condition.
# This figure corresponds to the manuscript comparison across all six
# experimental conditions.

make_four_panel_figure(
  df = data,
  group_var = "treatment",
  x_label = "Title Shown in Video",
  output_file = "averages_by_message_source.png"
)

# Figure: Mean likelihood of keeping the fish for any video treatment
# versus the no-video control group.

make_four_panel_figure(
  df = data,
  group_var = "treated",
  x_label = "Treatment Status",
  output_file = "averages_treated_untreated.png"
)


########################################
#9. ANOVA TESTS
########################################

# This section reproduces the ANOVA tests to be reported after
# revise-and-resubmit. The first set compares all six experimental
# treatment conditions. The second set pools all informational video
# treatments and compares them to the no-video control group.

########################################
# Six treatment conditions

anova_lower <- aov(lower ~ treatment, data = data)
anova_upper <- aov(upper ~ treatment, data = data)
anova_diff_lower <- aov(diff_pref_lower ~ treatment, data = data)
anova_diff_upper <- aov(diff_pref_upper ~ treatment, data = data)

summary(anova_lower)
summary(anova_upper)
summary(anova_diff_lower)
summary(anova_diff_upper)

########################################
# Any Video vs No Video

anova_lower_treated <- aov(lower ~ treated, data = data)
anova_upper_treated <- aov(upper ~ treated, data = data)
anova_diff_lower_treated <- aov(diff_pref_lower ~ treated, data = data)
anova_diff_upper_treated <- aov(diff_pref_upper ~ treated, data = data)

summary(anova_lower_treated)
summary(anova_upper_treated)
summary(anova_diff_lower_treated)
summary(anova_diff_upper_treated)

# Save ANOVA tables as CSV files for replication and archival purposes.
anova_by_message_source <- bind_rows(
  tidy(anova_lower) %>% mutate(outcome = "lower"),
  tidy(anova_upper) %>% mutate(outcome = "upper"),
  tidy(anova_diff_lower) %>% mutate(outcome = "diff_pref_lower"),
  tidy(anova_diff_upper) %>% mutate(outcome = "diff_pref_upper")
) %>%
  select(outcome, term, df, sumsq, meansq, statistic, p.value)

anova_any_video_vs_no_video <- bind_rows(
  tidy(anova_lower_treated) %>% mutate(outcome = "lower"),
  tidy(anova_upper_treated) %>% mutate(outcome = "upper"),
  tidy(anova_diff_lower_treated) %>% mutate(outcome = "diff_pref_lower"),
  tidy(anova_diff_upper_treated) %>% mutate(outcome = "diff_pref_upper")
) %>%
  select(outcome, term, df, sumsq, meansq, statistic, p.value)

############################################################
# 10. Save cleaned analytic dataset 
############################################################

# Save the cleaned analytic dataset used for the models and figures.
write_csv(data, "analytic_data_check.csv")


############################################################
# End of replication script
############################################################
