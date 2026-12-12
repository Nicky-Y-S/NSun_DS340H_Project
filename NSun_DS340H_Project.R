# DS 340H | Nicky Sun
# Primary childcare time in the 2023–2025 American Time Use Survey

library(tidyverse)
library(rpart)
library(rpart.plot)
library(randomForest)

data_dir <- "."
output_dir <- "."
years <- 2023:2025

dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)

# 1. DATA AND DEFINITIONS ----------------------------------------------------

read_atus_file <- function(file_type, year, columns) {
  path <- file.path(data_dir, paste0("atus", file_type, "_", year, ".dat"))
  if (!file.exists(path)) stop("Missing ATUS file: ", path)
  
  column_types <- setNames(rep(list(col_double()), length(columns)), columns)
  column_types$TUCASEID <- col_character()
  
  data <- read_csv(path, col_types = do.call(cols_only, column_types))
  missing_columns <- setdiff(columns, names(data))
  if (length(missing_columns)) {
    stop(path, " is missing: ", paste(missing_columns, collapse = ", "))
  }
  stop_for_problems(data)
  data
}

# 2. DATA PREPARATION --------------------------------------------------------

clean_atus <- function(survey_year) {
  respondents <- read_atus_file("resp", survey_year, c(
    "TUCASEID", "TRHHCHILD", "TRYHHCHILD", "TRCHILDNUM",
    "TELFS", "TRSPPRES", "TUDIARYDAY"
  ))
  roster <- read_atus_file(
    "rost", survey_year, c("TUCASEID", "TULINENO", "TEAGE", "TESEX")
  ) %>%
    filter(TULINENO == 1) %>%
    select(-TULINENO)
  cps <- read_atus_file(
    "cps", survey_year, c("TUCASEID", "TULINENO", "PEEDUCA")
  ) %>%
    filter(TULINENO == 1) %>%
    select(-TULINENO)
  
  stopifnot(!anyNA(respondents$TUCASEID), !anyDuplicated(respondents$TUCASEID))
  
  eligible <- respondents %>%
    left_join(roster, by = "TUCASEID", relationship = "one-to-one") %>%
    filter(TEAGE >= 18, TRHHCHILD == 1) %>%
    left_join(cps, by = "TUCASEID", relationship = "one-to-one")
  
  # Activity groups 0301, 0302, and 0303 cover care, education, and
  # health-related activities for household children.
  diary_totals <- read_atus_file("act", survey_year, c(
    "TUCASEID", "TUTIER1CODE", "TUTIER2CODE", "TUACTDUR24"
  )) %>%
    semi_join(eligible, by = "TUCASEID") %>%
    mutate(
      is_childcare = case_when(
        is.na(TUTIER1CODE) | TUTIER1CODE < 0 ~ NA,
        TUTIER1CODE != 3 ~ FALSE,
        is.na(TUTIER2CODE) | TUTIER2CODE < 0 ~ NA,
        TRUE ~ TUTIER2CODE %in% 1:3
      ),
      duration = if_else(between(TUACTDUR24, 0, 1440), TUACTDUR24, NA_real_)
    ) %>%
    group_by(TUCASEID) %>%
    # A diary with no matching activities sums to zero.
    # An unknown activity code or childcare duration leaves the total unknown.
    summarise(childcare_minutes = sum(if_else(is_childcare, duration, 0)),
              .groups = "drop")
  
  eligible %>%
    left_join(diary_totals, by = "TUCASEID", relationship = "one-to-one") %>%
    transmute(
      respondent_id = TUCASEID,
      year = survey_year,
      childcare_minutes = if_else(between(childcare_minutes, 0, 1440),
                                  childcare_minutes, NA_real_),
      youngest_child_age = if_else(between(TRYHHCHILD, 0, 17), TRYHHCHILD, NA_real_),
      sex_original = TESEX,
      sex_female = case_when(TESEX == 1 ~ 0L, TESEX == 2 ~ 1L),
      number_of_children = if_else(TRCHILDNUM >= 1, TRCHILDNUM, NA_real_),
      respondent_age = TEAGE,
      employment_original = TELFS,
      employment_status = case_when(
        TELFS %in% 1:2 ~ 1L,
        TELFS %in% 3:5 ~ 0L
      ),
      education_original = PEEDUCA,
      education_level = case_when(
        PEEDUCA %in% 31:38 ~ 1L,
        PEEDUCA == 39 ~ 2L,
        PEEDUCA %in% 40:42 ~ 3L,
        PEEDUCA == 43 ~ 4L,
        PEEDUCA %in% 44:46 ~ 5L
      ),
      partner_original = TRSPPRES,
      spouse_partner_present = case_when(
        TRSPPRES %in% 1:2 ~ 1L,
        TRSPPRES == 3 ~ 0L
      ),
      diary_day_original = TUDIARYDAY,
      # ATUS codes Sunday as 1 and Saturday as 7.
      diary_weekend = case_when(
        TUDIARYDAY %in% 2:6 ~ 0L,
        TUDIARYDAY %in% c(1, 7) ~ 1L
      )
    )
}

predictors <- c(
  "youngest_child_age", "sex_female", "number_of_children", "respondent_age",
  "employment_status", "education_level", "spouse_partner_present",
  "diary_weekend", "year"
)
analysis_columns <- c("childcare_minutes", predictors)

atus_combined <- map(years, clean_atus) %>%
  bind_rows() %>%
  select(respondent_id, all_of(analysis_columns), everything())
stopifnot(!anyDuplicated(atus_combined$respondent_id))

missingness_by_year <- atus_combined %>%
  group_by(year) %>%
  summarise(
    n = n(),
    across(all_of(setdiff(analysis_columns, "year")), ~ sum(is.na(.x))),
    .groups = "drop"
  )
print(missingness_by_year, width = Inf)

# Use the same complete cases and variable order for visualization and modeling.
scatter_data <- atus_combined %>%
  select(all_of(analysis_columns)) %>%
  drop_na()

model_data <- scatter_data %>%
  mutate(
    sex_female = factor(sex_female, 0:1, c("Male", "Female")),
    employment_status = factor(employment_status, 0:1, c("Not employed", "Employed")),
    education_level = factor(education_level, 1:5, c(
      "Less than high school", "High school", "Some college or associate degree",
      "Bachelor's degree", "Graduate or professional degree"
    )),
    spouse_partner_present = factor(spouse_partner_present, 0:1, c("No", "Yes")),
    diary_weekend = factor(diary_weekend, 0:1, c("Weekday", "Weekend")),
    year = factor(year, levels = years)
  )

cat("Eligible respondents:", nrow(atus_combined),
    "| Complete cases:", nrow(model_data), "\n")

write_csv(atus_combined, file.path(output_dir, "atus_combined_2023_2025.csv"))
write_csv(model_data, file.path(output_dir, "atus_model_data.csv"))

# 3. EXPLORATORY VISUALIZATIONS ----------------------------------------------

# Figure 1: use this numeric export for both ShowMyData matrices.
write_csv(scatter_data, file.path(output_dir, "atus_scatterplot_data.csv"))

poster_theme <- theme_minimal(base_size = 16) +
  theme(
    axis.title = element_text(size = 18, face = "bold"),
    axis.title.x = element_text(margin = ggplot2::margin(t = 10)),
    axis.title.y = element_text(margin = ggplot2::margin(r = 10)),
    axis.text = element_text(size = 14, colour = "grey15"),
    legend.position = "top",
    legend.title = element_text(size = 16, face = "bold"),
    legend.text = element_text(size = 15),
    panel.grid.major.x = element_blank(),
    panel.grid.minor = element_blank(),
    plot.caption = element_text(size = 14, colour = "grey30", hjust = 0),
    strip.text = element_text(size = 16, face = "bold"),
    panel.spacing = unit(1.2, "lines")
  )

# Save every figure at the same width so text prints at the same size when
# each figure is placed at the same width on the poster.
figure_width <- 10

save_figure <- function(plot, filename, height, width = figure_width) {
  ggsave(file.path(output_dir, filename), plot,
         width = width, height = height, units = "in")
}

# Figure 2: individual diaries and unadjusted linear fits by respondent sex.
interaction_plot <- ggplot(
  model_data, aes(youngest_child_age, childcare_minutes,
                  colour = sex_female, fill = sex_female)
) +
  geom_point(
    position = position_jitter(width = 0.23, height = 0, seed = 123),
    alpha = 0.35, size = 1.2
  ) +
  geom_smooth(aes(linetype = sex_female), method = "lm", formula = y ~ x,
              se = TRUE, level = 0.95, alpha = 0.4, linewidth = 1.1) +
  scale_colour_manual(values = c(Male = "#0072B2", Female = "#D55E00")) +
  scale_fill_manual(values = c(Male = "#0072B2", Female = "#D55E00")) +
  scale_linetype_manual(values = c(Male = "dashed", Female = "solid")) +
  scale_x_continuous(breaks = 0:17, expand = expansion(add = 0.4)) +
  labs(
    x = "Age of youngest household child (years)",
    y = "Primary childcare (minutes per day)",
    colour = "Respondent sex", fill = "Respondent sex",
    linetype = "Respondent sex"
  ) +
  poster_theme

print(interaction_plot)
save_figure(interaction_plot, "atus_childcare_age_by_sex.pdf", height = 5.5)

# 4. MODEL FITTING -----------------------------------------------------------

set.seed(123)
train_index <- sample.int(nrow(model_data), floor(0.8 * nrow(model_data)))
train_data <- model_data[train_index, ]
test_data <- model_data[-train_index, ]
baseline_pred <- rep(mean(train_data$childcare_minutes), nrow(test_data))

cat("Training observations:", nrow(train_data),
    "| Test observations:", nrow(test_data), "\n")

lm_formula <- childcare_minutes ~
  youngest_child_age * sex_female + sex_female * diary_weekend * year +
  number_of_children + respondent_age + employment_status +
  education_level + spouse_partner_present

# Treatment coding makes the first factor level the reference.
factor_predictors <- names(train_data)[vapply(train_data, is.factor, logical(1))]
treatment_contrasts <- setNames(rep(list("contr.treatment"), length(factor_predictors)),
                                factor_predictors)

lm_model <- lm(lm_formula, data = train_data, contrasts = treatment_contrasts)

tree_formula <- reformulate(predictors, response = "childcare_minutes")
tree_model <- rpart(
  tree_formula, data = train_data, method = "anova",
  control = rpart.control(maxdepth = 3, minsplit = 30, minbucket = 15,
                          cp = 0.01, xval = 10)
)
rf_model <- randomForest(
  tree_formula, data = train_data, ntree = 500, mtry = 3, importance = TRUE
)

# 5. YOUNGEST-CHILD AGE AND RESPONDENT SEX ------------------------------------

# Table 2: the full regression coefficient table.
# Rename individual terms, then join the parts of each interaction label.
coefficient_labels <- c(
  "(Intercept)" = "Intercept",
  "youngest_child_age" = "Age of youngest household child",
  "sex_femaleFemale" = "Female",
  "diary_weekendWeekend" = "Weekend",
  "year2024" = "2024",
  "year2025" = "2025",
  "number_of_children" = "Number of household children under 18",
  "respondent_age" = "Respondent age",
  "employment_statusEmployed" = "Employed (vs. not employed)",
  "education_levelHigh school" = "High school",
  "education_levelSome college or associate degree" = "Some college or associate degree",
  "education_levelBachelor's degree" = "Bachelor's degree",
  "education_levelGraduate or professional degree" = "Graduate or professional degree",
  "spouse_partner_presentYes" = "Spouse or partner present (vs. absent)"
)

label_coefficient <- function(term) {
  parts <- strsplit(term, ":", fixed = TRUE)[[1]]
  paste(coalesce(unname(coefficient_labels[parts]), parts), collapse = " × ")
}

regression_results <- broom::tidy(lm_model, conf.int = TRUE, conf.level = 0.95)

regression_table <- regression_results %>%
  transmute(
    Coefficient = map_chr(term, label_coefficient),
    Coefficient = recode(
      Coefficient,
      "Female" = "Female (vs. male)",
      "Weekend" = "Weekend (vs. weekday)",
      "2024" = "2024 (vs. 2023)",
      "2025" = "2025 (vs. 2023)",
      "Age of youngest household child × Female" = "Youngest-child age × Female"
    ),
    Estimate = sprintf("%.2f", estimate),
    `Standard error` = sprintf("%.2f", std.error),
    `95% CI` = sprintf("[%.2f, %.2f]", conf.low, conf.high),
    `p-value` = if_else(p.value < 0.001, "<0.001", sprintf("%.3f", p.value))
  )

print(regression_table, n = Inf, width = Inf)
write_csv(regression_table, file.path(output_dir, "atus_regression_table.csv"))

# 6. REGRESSION TREE AND HELD-OUT MODEL PERFORMANCE --------------------------

# Figure 3: split questions, predicted means, and training sample sizes.
split_questions <- function(x, labs, digits, varlen, faclen) {
  questions <- c(
    "youngest_child_age >= 4.5" = "Youngest child 5+ years old?",
    "youngest_child_age >= 10.5" = "Youngest child 11+ years old?",
    "sex_female = Male" = "Male respondent?",
    "youngest_child_age >= 0.5" = "Youngest child 1+ years old?"
  )
  for (label in names(questions)) {
    labs <- sub(label, questions[[label]], labs, fixed = TRUE)
  }
  labs
}

printcp(tree_model)
draw_tree <- function() {
  rpart.plot(
    tree_model, type = 2, extra = 1, under = TRUE, fallen.leaves = FALSE,
    branch = 0, digits = 3, roundint = FALSE, cex = 1.3, yesno = 2,
    split.fun = split_questions
  )
}

draw_tree()
pdf(file.path(output_dir, "atus_decision_tree.pdf"),
    width = figure_width, height = 6, pointsize = 12)
draw_tree()
dev.off()

# Table 3: compare all four models on the same held-out respondents.
actual <- test_data$childcare_minutes
test_predictions <- list(
  "Training-mean baseline" = baseline_pred,
  "Multiple linear regression" = predict(lm_model, newdata = test_data),
  "Decision tree" = predict(tree_model, newdata = test_data),
  "Random forest" = predict(rf_model, newdata = test_data)
)

stopifnot(
  all(is.finite(actual)),
  all(map_lgl(test_predictions,
              ~ length(.x) == length(actual) && all(is.finite(.x))))
)

performance_table <- imap_dfr(test_predictions, function(predicted, model_name) {
  error <- actual - predicted
  tibble(
    Model = model_name,
    MAE = mean(abs(error)),
    RMSE = sqrt(mean(error^2)),
    `C-index` = survival::concordance(actual ~ predicted, reverse = FALSE)$concordance,
    `R²` = 1 - sum(error^2) / sum((actual - mean(actual))^2)
  )
})

performance_display <- performance_table %>%
  mutate(
    across(c(MAE, RMSE), ~ round(.x, 1)),
    across(c(`C-index`, `R²`), ~ round(.x, 3))
  )

print(performance_display, width = Inf)
write_csv(performance_display, file.path(output_dir, "atus_model_performance.csv"))

# 7. TEMPORAL RESULTS: WEEKDAY VS. WEEKEND, 2023–2025 -------------------------

# Compare women and men within each year and day type at youngest-child age 5.
comparison_cells <- expand_grid(
  year = factor(as.character(years), levels = lm_model$xlevels$year),
  diary_weekend = factor(c("Weekday", "Weekend"),
                         levels = lm_model$xlevels$diary_weekend)
)

comparison_rows <- train_data[rep(1L, nrow(comparison_cells)), ] %>%
  mutate(
    year = comparison_cells$year,
    diary_weekend = comparison_cells$diary_weekend,
    youngest_child_age = 5
  )

design_by_sex <- function(sex) {
  rows <- comparison_rows %>%
    mutate(sex_female = factor(sex, levels = lm_model$xlevels$sex_female))
  model.matrix(
    delete.response(terms(lm_model)), data = rows,
    contrasts.arg = lm_model$contrasts, xlev = lm_model$xlevels
  )[, names(coef(lm_model)), drop = FALSE]
}

# Use coefficient covariances to calculate the SE of each women-minus-men contrast.
women_minus_men <- design_by_sex("Female") - design_by_sex("Male")
temporal_df <- df.residual(lm_model)
critical_value <- qt(0.975, df = temporal_df)

temporal_estimates <- comparison_cells %>%
  mutate(
    estimate = drop(women_minus_men %*% coef(lm_model)),
    std_error = sqrt(rowSums((women_minus_men %*% vcov(lm_model)) * women_minus_men)),
    lower_95 = estimate - critical_value * std_error,
    upper_95 = estimate + critical_value * std_error,
    p_value = 2 * pt(-abs(estimate / std_error), df = temporal_df)
  )

# Table 4: women minus men, with estimates in minutes per day.
temporal_table <- temporal_estimates %>%
  transmute(
    Year = year,
    `Day type` = diary_weekend,
    `Women minus men (minutes/day)` = sprintf("%.2f", estimate),
    `Standard error` = sprintf("%.2f", std_error),
    `95% CI` = sprintf("[%.2f, %.2f]", lower_95, upper_95),
    `p-value` = if_else(p_value < 0.001, "<0.001", sprintf("%.3f", p_value))
  )

print(temporal_table, width = Inf)
write_csv(temporal_table, file.path(output_dir, "atus_temporal_results_table.csv"))

# Figure 4: the same six estimates with 95% CIs, labeled with estimates and p-values.
temporal_plot_data <- temporal_estimates %>%
  mutate(
    p_label = if_else(p_value < 0.001, "p < 0.001", sprintf("p = %.3f", p_value)),
    label = sprintf("%.1f\n%s", estimate, p_label)
  )

day_colours <- c(Weekday = "#009E73", Weekend = "#CC79A7")
dodge <- position_dodge(width = 0.45)

temporal_plot <- ggplot(
  temporal_plot_data,
  aes(year, estimate, colour = diary_weekend, shape = diary_weekend,
      group = diary_weekend)
) +
  geom_hline(yintercept = 0, linetype = "dashed", colour = "grey40") +
  geom_errorbar(aes(ymin = lower_95, ymax = upper_95),
                position = dodge, width = 0.12, linewidth = 0.9) +
  geom_point(position = dodge, size = 4.5) +
  geom_text(aes(y = upper_95, label = label), position = dodge,
            vjust = -0.35, size = 4.3, lineheight = 0.9, show.legend = FALSE) +
  scale_colour_manual(values = day_colours) +
  scale_shape_manual(values = c(Weekday = 16, Weekend = 17)) +
  scale_y_continuous(breaks = seq(-20, 90, 10),
                     expand = expansion(mult = c(0.03, 0.15))) +
  labs(
    x = "Survey year",
    y = "Women minus men in predicted primary childcare\n(minutes per day)",
    colour = "Day type", shape = "Day type"
  ) +
  poster_theme +
  theme(panel.grid.major.y = element_line(colour = "grey85"))

print(temporal_plot)
save_figure(temporal_plot, "atus_weekday_weekend_sex_differences.pdf", height = 6.5)

# Figure 4b: the individual respondents underlying Figure 4a.
# Step 1. Move every training respondent to the Figure 4a reference profile
# (youngest child age 5, other predictors at typical values), keeping their own
# sex, day type, year, and deviation from the model:
#   adjusted = recorded minutes - prediction for own characteristics
#              + prediction for the reference profile
# Step 2. Express each adjusted value relative to the men's average in the same
# year and day type. Because the model includes the full sex x weekend x year
# interaction, residuals average zero within each of these 12 groups, so men's
# dots average exactly 0 and women's dots average exactly the Figure 4a estimate.
most_common <- function(x) {
  factor(names(which.max(table(x))), levels = levels(x))
}

reference_values <- list(
  youngest_child_age = 5,
  number_of_children = median(train_data$number_of_children),
  respondent_age = median(train_data$respondent_age),
  employment_status = most_common(train_data$employment_status),
  education_level = most_common(train_data$education_level),
  spouse_partner_present = most_common(train_data$spouse_partner_present)
)

# Model prediction for men at the reference profile in each year and day type.
men_reference <- expand_grid(
  year = factor(as.character(years), levels = levels(train_data$year)),
  diary_weekend = factor(c("Weekday", "Weekend"),
                         levels = levels(train_data$diary_weekend))
) %>%
  mutate(sex_female = factor("Male", levels = levels(train_data$sex_female)),
         !!!reference_values) %>%
  mutate(men_reference = predict(lm_model, newdata = .)) %>%
  select(year, diary_weekend, men_reference)

sex_offset <- c(Male = -0.2, Female = 0.2)

set.seed(123)
individual_differences <- train_data %>%
  mutate(
    own_prediction = predict(lm_model, newdata = train_data),
    reference_prediction = predict(
      lm_model, newdata = mutate(train_data, !!!reference_values)
    ),
    adjusted_minutes = childcare_minutes - own_prediction + reference_prediction
  ) %>%
  left_join(men_reference, by = c("year", "diary_weekend")) %>%
  mutate(
    relative_to_men = adjusted_minutes - men_reference,
    x_position = as.numeric(year) + sex_offset[as.character(sex_female)] +
      runif(n(), -0.12, 0.12)
  )

# Check: men average 0, and women average the Figure 4a estimate, in every cell.
check_means <- individual_differences %>%
  group_by(year, diary_weekend, sex_female) %>%
  summarise(mean_relative = mean(relative_to_men), .groups = "drop") %>%
  pivot_wider(names_from = sex_female, values_from = mean_relative) %>%
  left_join(select(temporal_plot_data, year, diary_weekend, estimate),
            by = c("year", "diary_weekend"))
stopifnot(all(abs(check_means$Male) < 1e-6),
          all(abs(check_means$Female - check_means$estimate) < 1e-6))

# Y-axis wide enough to show every respondent, rounded out to the nearest 100.
y_limits <- c(floor(min(individual_differences$relative_to_men) / 100) * 100,
              ceiling(max(individual_differences$relative_to_men) / 100) * 100)
print(y_limits)

# Group averages: men at 0, women at the Figure 4a estimate with its 95% CI.
men_summary <- temporal_plot_data %>%
  transmute(year, diary_weekend,
            x_position = as.numeric(year) + sex_offset[["Male"]],
            average = 0)

women_summary <- temporal_plot_data %>%
  mutate(x_position = as.numeric(year) + sex_offset[["Female"]],
         label_y = y_limits[2] - 0.05 * diff(y_limits))

sex_colours <- c(Male = "#0072B2", Female = "#D55E00")

individual_difference_plot <- ggplot() +
  geom_hline(yintercept = 0, linetype = "dashed", colour = "grey30",
             linewidth = 0.8) +
  geom_point(
    data = individual_differences,
    aes(x_position, relative_to_men, colour = sex_female),
    alpha = 0.25, size = 1
  ) +
  # Men's average (0 by construction).
  geom_point(
    data = men_summary,
    aes(x_position, average),
    shape = 21, size = 4, stroke = 1.2, colour = "black", fill = "#0072B2"
  ) +
  # Women's average (the Figure 4a estimate) with its 95% CI.
  geom_errorbar(
    data = women_summary,
    aes(x = x_position, ymin = lower_95, ymax = upper_95),
    width = 0.12, linewidth = 1, colour = "black"
  ) +
  geom_point(
    data = women_summary,
    aes(x_position, estimate),
    shape = 21, size = 4, stroke = 1.2, colour = "black", fill = "#D55E00"
  ) +
  geom_label(
    data = women_summary,
    aes(x = x_position, y = label_y, label = label),
    size = 3.8, lineheight = 0.9, label.size = 0, fill = "white", alpha = 0.9
  ) +
  facet_wrap(vars(diary_weekend)) +
  coord_cartesian(ylim = y_limits) +
  scale_colour_manual(values = sex_colours) +
  scale_x_continuous(breaks = seq_along(years), labels = years) +
  scale_y_continuous(breaks = seq(y_limits[1], y_limits[2], 100)) +
  labs(
    x = "Survey year",
    y = "Adjusted primary childcare relative to\nmen's average (minutes per day)",
    colour = "Respondent sex"
  ) +
  poster_theme +
  theme(panel.grid.major.y = element_line(colour = "grey85")) +
  guides(colour = guide_legend(override.aes = list(alpha = 1, size = 3)))

print(individual_difference_plot)
save_figure(individual_difference_plot,
            "atus_individual_sex_differences.pdf", height = 8)

# 8. MODEL DIAGNOSTICS -------------------------------------------------------

# Held-out predictions for the three fitted models.
diagnostic_models <- c(
  "Multiple linear regression", "Decision tree", "Random forest"
)

diagnostic_data <- imap_dfr(
  test_predictions[diagnostic_models],
  function(predicted, model_name) {
    tibble(
      model = model_name,
      observed = test_data$childcare_minutes,
      predicted = as.numeric(predicted)
    )
  }
) %>%
  mutate(model = factor(model, levels = diagnostic_models))

# Use the same scale and the same breaks on both axes and across all panels.
minute_limits <- range(c(diagnostic_data$observed, diagnostic_data$predicted))
minute_breaks <- seq(0, 1000, 250)
minute_labels <- if_else(minute_breaks %% 500 == 0,
                         scales::comma(minute_breaks), "")

# Slope and correlation of predicted on observed minutes for each model.
# A slope of 1 with points on the 45-degree line would mean perfect predictions.
diagnostic_fits <- diagnostic_data %>%
  group_by(model) %>%
  summarise(
    slope = coef(lm(predicted ~ observed))[["observed"]],
    correlation = cor(observed, predicted),
    .groups = "drop"
  ) %>%
  mutate(label = sprintf("slope = %.2f\nr = %.2f", slope, correlation))

print(diagnostic_fits)

predicted_vs_actual <- ggplot(diagnostic_data, aes(observed, predicted)) +
  geom_abline(intercept = 0, slope = 1, colour = "grey45",
              linetype = "dotted", linewidth = 1) +
  geom_point(colour = "grey25", alpha = 0.30, size = 1.3) +
  geom_smooth(method = "lm", formula = y ~ x, se = TRUE,
              colour = "black", fill = "grey60", linewidth = 1.1) +
  geom_label(
    data = diagnostic_fits,
    aes(x = minute_limits[1], y = minute_limits[2], label = label),
    hjust = 0, vjust = 1, size = 4.5, lineheight = 0.9,
    label.size = 0, fill = "white", alpha = 0.9
  ) +
  facet_wrap(vars(model), nrow = 1) +
  scale_x_continuous(breaks = minute_breaks, labels = minute_labels) +
  scale_y_continuous(breaks = minute_breaks, labels = minute_labels) +
  coord_equal(xlim = minute_limits, ylim = minute_limits) +
  labs(
    x = "Observed primary childcare (minutes per day)",
    y = "Predicted primary childcare\n(minutes per day)"
  ) +
  poster_theme +
  theme(
    panel.grid.major.x = element_line(colour = "grey85"),
    panel.grid.major.y = element_line(colour = "grey85")
  )

print(predicted_vs_actual)
save_figure(predicted_vs_actual, "atus_predicted_vs_actual.pdf", height = 4.8)

# Training residuals for the fitted multiple linear regression.
# Positive residuals indicate underprediction.
mlr_diagnostics <- tibble(
  fitted_minutes = fitted(lm_model),
  residual_minutes = residuals(lm_model)
)

mlr_residual_plot <- ggplot(mlr_diagnostics, aes(fitted_minutes, residual_minutes)) +
  geom_hline(yintercept = 0, colour = "black", linetype = "dashed", linewidth = 0.8) +
  geom_point(colour = "grey25", alpha = 0.30, size = 1.3) +
  labs(
    x = "Fitted primary childcare (minutes per day)",
    y = "Residual (observed minus fitted minutes)"
  ) +
  poster_theme

print(mlr_residual_plot)
save_figure(mlr_residual_plot, "atus_mlr_residuals_vs_fitted.pdf", height = 5.5)

# 9. RANDOM FOREST VARIABLE IMPORTANCE ---------------------------------------

# Figure 7: permutation importance (%IncMSE), measured as how much the forest's
# out-of-bag prediction error rises when one predictor's values are shuffled.
importance_labels <- c(
  youngest_child_age = "Age of youngest household child",
  sex_female = "Respondent sex",
  number_of_children = "Number of household children",
  respondent_age = "Respondent age",
  employment_status = "Employment status",
  education_level = "Education",
  spouse_partner_present = "Spouse or partner present",
  diary_weekend = "Weekend vs. weekday",
  year = "Survey year"
)

rf_importance <- importance(rf_model, type = 1) %>%
  as.data.frame() %>%
  rownames_to_column("predictor") %>%
  transmute(
    predictor = unname(importance_labels[predictor]),
    inc_mse = `%IncMSE`
  ) %>%
  mutate(predictor = fct_reorder(predictor, inc_mse))

# Table 5: rounded for display.
importance_table <- rf_importance %>%
  arrange(desc(inc_mse)) %>%
  transmute(
    Predictor = as.character(predictor),
    `%IncMSE` = sprintf("%.2f", inc_mse)
  )

print(importance_table)
write_csv(importance_table, file.path(output_dir, "atus_rf_variable_importance.csv"))

# 10. SAVE OBJECTS FOR THE SHINY APP ------------------------------------------

saveRDS(lm_model, file.path(output_dir, "atus_lm_model.rds"))
saveRDS(model_data, file.path(output_dir, "atus_model_data.rds"))
