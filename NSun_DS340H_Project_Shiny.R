# DS 340H | Nicky Sun
# Shiny app: explore individual primary childcare diaries and predicted minutes
# by youngest-child age, respondent sex, day type, and survey year.
# Requires atus_lm_model.rds and atus_model_data.rds, saved by the main script.

library(shiny)
library(tidyverse)

# 1. LOAD MODEL AND DATA -------------------------------------------------------

lm_model <- readRDS("atus_lm_model.rds")
model_data <- readRDS("atus_model_data.rds")

xlev <- lm_model$xlevels
ages <- 0:17
sex_colours <- c(Male = "#0072B2", Female = "#D55E00")
sex_lines <- c(Male = "dashed", Female = "solid")
critical_value <- qt(0.975, df.residual(lm_model))

# Jitter is computed once and stored, so clicks match the dots as drawn.
set.seed(123)
model_data <- model_data %>%
  mutate(
    respondent = row_number(),
    sex = factor(as.character(sex_female), levels = c("Male", "Female")),
    day = factor(diary_weekend, levels = xlev$diary_weekend),
    zero = as.numeric(childcare_minutes == 0),
    age_jitter = youngest_child_age + runif(n(), -0.25, 0.25),
    zero_jitter = zero + runif(n(), -0.04, 0.04)
  )

# Predictors not shown as inputs are held at typical values. None of them
# interacts with sex in the model, so they shift both lines equally and do not
# change the women-minus-men difference.
most_common <- function(x) names(which.max(table(x)))
typical <- list(
  number_of_children = median(model_data$number_of_children),
  respondent_age = median(model_data$respondent_age),
  employment_status = most_common(model_data$employment_status),
  education_level = most_common(model_data$education_level),
  spouse_partner_present = most_common(model_data$spouse_partner_present)
)

app_theme <- theme_minimal(base_size = 15) +
  theme(
    legend.position = "top",
    panel.grid.minor = element_blank(),
    axis.title = element_text(face = "bold"),
    strip.text = element_text(size = 15, face = "bold"),
    plot.caption = element_text(size = 12, colour = "grey30", hjust = 0)
  )

# Design matrix in the same column order as the model coefficients.
design_matrix <- function(rows) {
  model.matrix(
    delete.response(terms(lm_model)), data = rows,
    contrasts.arg = lm_model$contrasts, xlev = xlev
  )[, names(coef(lm_model)), drop = FALSE]
}

# 2. USER INTERFACE ------------------------------------------------------------

ui <- fluidPage(
  titlePanel("Primary Childcare Time by Youngest-Child Age and Sex, ATUS 2023–2025"),
  sidebarLayout(
    sidebarPanel(
      h4("Scenario"),
      sliderInput("age", "Age of youngest household child (years)",
                  min = 0, max = 17, value = 5, step = 1),
      radioButtons("year", "Survey year", choices = xlev$year,
                   selected = "2023", inline = TRUE),
      checkboxInput("zoom", "Zoom to 0–400 minutes", value = FALSE),
      hr(),
      h4("Other predictors (held fixed)"),
      p(sprintf(
        paste(
          "Employment status: %s; spouse or partner present: %s; education: %s;",
          "number of household children: %g; respondent age: %g.",
          "These are the most common categories and median values in the data.",
          "Changing them would shift both lines equally, so the difference between",
          "women and men would stay the same."
        ),
        typical$employment_status, typical$spouse_partner_present,
        typical$education_level, typical$number_of_children, typical$respondent_age
      ))
    ),
    mainPanel(
      tabsetPanel(
        tabPanel(
          "Predicted minutes",
          p("Each dot is one respondent's diary day in the selected survey year,",
            "jittered horizontally; darker dots have a youngest child of the selected",
            "age. Lines show predicted minutes from the multiple linear regression,",
            "with shaded 95% confidence intervals. The black bracket shows how many",
            "more minutes women are predicted to spend than men at the selected age.",
            strong("Click any dot to see that respondent's characteristics.")),
          plotOutput("prediction_plot", height = "520px", click = "prediction_click"),
          uiOutput("respondent_heading"),
          tableOutput("respondent_table")
        ),
        tabPanel(
          "Zero minutes",
          p("Each dot is one respondent in the selected survey year: dots at the top",
            "recorded 0 minutes of primary childcare on their diary day, and dots at",
            "the bottom recorded some. The line shows the share recording 0 minutes",
            "at each youngest-child age, with 95% CIs (descriptive, not model-based).",
            "Zero means none was recorded that day, not that the respondent has no",
            "childcare responsibilities."),
          radioButtons("zero_day", "Day type",
                       choices = c("All days", xlev$diary_weekend), inline = TRUE),
          plotOutput("zero_plot", height = "480px")
        )
      )
    )
  )
)

# 3. SERVER --------------------------------------------------------------------

server <- function(input, output) {
  
  # One row per youngest-child age for a given sex and day type.
  profile_rows <- function(sex, day) {
    tibble(
      youngest_child_age = ages,
      sex_female = factor(sex, levels = xlev$sex_female),
      diary_weekend = factor(day, levels = xlev$diary_weekend),
      year = factor(input$year, levels = xlev$year),
      number_of_children = typical$number_of_children,
      respondent_age = typical$respondent_age,
      employment_status = factor(typical$employment_status,
                                 levels = xlev$employment_status),
      education_level = factor(typical$education_level,
                               levels = xlev$education_level),
      spouse_partner_present = factor(typical$spouse_partner_present,
                                      levels = xlev$spouse_partner_present)
    )
  }
  
  # Individual respondents in the selected year.
  observed <- reactive({
    model_data %>%
      filter(year == input$year) %>%
      mutate(selected = youngest_child_age == input$age)
  })
  
  # Predicted minutes with 95% CIs for each sex and day type.
  predictions <- reactive({
    expand_grid(sex = c("Male", "Female"), day = xlev$diary_weekend) %>%
      pmap_dfr(function(sex, day) {
        pred <- predict(lm_model, newdata = profile_rows(sex, day),
                        interval = "confidence")
        tibble(
          age = ages,
          sex = factor(sex, levels = c("Male", "Female")),
          day = factor(day, levels = xlev$diary_weekend),
          fit = pred[, "fit"], lower = pred[, "lwr"], upper = pred[, "upr"]
        )
      })
  })
  
  # Women-minus-men difference at the selected age, with its 95% CI from the
  # coefficient covariance matrix (the same method as Table 5 in the supplement).
  gap_at_age <- reactive({
    map_dfr(xlev$diary_weekend, function(day) {
      contrast <- design_matrix(profile_rows("Female", day)) -
        design_matrix(profile_rows("Male", day))
      contrast <- contrast[ages == input$age, , drop = FALSE]
      estimate <- drop(contrast %*% coef(lm_model))
      std_error <- sqrt(drop(contrast %*% vcov(lm_model) %*% t(contrast)))
      tibble(
        day = factor(day, levels = xlev$diary_weekend),
        estimate = estimate,
        lower = estimate - critical_value * std_error,
        upper = estimate + critical_value * std_error
      )
    })
  })
  
  # Bracket endpoints: men's and women's predicted values at the selected age.
  brackets <- reactive({
    predictions() %>%
      filter(age == input$age) %>%
      select(day, sex, fit) %>%
      pivot_wider(names_from = sex, values_from = fit) %>%
      left_join(gap_at_age(), by = "day") %>%
      mutate(
        label = sprintf("%+.0f min\n[%.0f, %.0f]", estimate, lower, upper),
        label_x = if_else(input$age <= 12, input$age + 0.5, input$age - 0.5),
        label_hjust = if_else(input$age <= 12, 0, 1),
        label_y = pmax(Male, Female) + 40
      )
  })
  
  # Clicked respondent: the nearest dot to the click, cleared when the year changes.
  clicked_id <- reactiveVal(NULL)
  
  observeEvent(input$prediction_click, {
    nearest <- nearPoints(observed(), input$prediction_click,
                          xvar = "age_jitter", yvar = "childcare_minutes",
                          threshold = 10, maxpoints = 1)
    clicked_id(if (nrow(nearest) == 1) nearest$respondent else NULL)
  })
  
  observeEvent(input$year, clicked_id(NULL))
  
  clicked <- reactive({
    req(clicked_id())
    filter(observed(), respondent == clicked_id())
  })
  
  output$prediction_plot <- renderPlot({
    points <- observed()
    
    plot <- ggplot(predictions(), aes(age, fit)) +
      geom_hline(yintercept = 0, colour = "grey60") +
      geom_point(
        data = filter(points, !selected),
        aes(age_jitter, childcare_minutes, colour = sex), inherit.aes = FALSE,
        alpha = 0.2, size = 1.3
      ) +
      geom_point(
        data = filter(points, selected),
        aes(age_jitter, childcare_minutes, colour = sex), inherit.aes = FALSE,
        alpha = 0.75, size = 1.8
      ) +
      geom_ribbon(aes(ymin = lower, ymax = upper, fill = sex),
                  alpha = 0.3, colour = NA) +
      geom_line(aes(colour = sex, linetype = sex), linewidth = 1.4) +
      geom_segment(
        data = brackets(),
        aes(x = input$age, xend = input$age, y = Male, yend = Female),
        inherit.aes = FALSE, linewidth = 1.1,
        arrow = arrow(ends = "both", angle = 90, length = unit(0.12, "inches"))
      ) +
      geom_label(
        data = brackets(),
        aes(x = label_x, y = label_y, label = label, hjust = label_hjust),
        inherit.aes = FALSE, size = 4.5, fontface = "bold",
        label.size = 0, fill = "white", alpha = 0.9
      )
    
    # Ring around the clicked respondent.
    if (!is.null(clicked_id())) {
      plot <- plot +
        geom_point(
          data = clicked(), aes(age_jitter, childcare_minutes),
          inherit.aes = FALSE, shape = 21, size = 5, stroke = 1.5,
          colour = "black", fill = NA
        )
    }
    
    plot +
      facet_wrap(vars(day)) +
      coord_cartesian(ylim = if (input$zoom) c(-20, 400) else NULL) +
      scale_colour_manual(values = sex_colours) +
      scale_fill_manual(values = sex_colours) +
      scale_linetype_manual(values = sex_lines) +
      scale_x_continuous(breaks = seq(0, 17, 2)) +
      labs(
        x = "Age of youngest household child (years)",
        y = "Primary childcare (minutes per day)",
        colour = "Respondent sex", fill = "Respondent sex",
        linetype = "Respondent sex",
        caption = sprintf(
          "Dots: %s respondents in %s (all characteristics). Lines: predictions for the held-fixed profile.",
          format(nrow(points), big.mark = ","), input$year
        )
      ) +
      app_theme
  })
  
  output$respondent_heading <- renderUI({
    if (is.null(clicked_id())) {
      p(em("No respondent selected."))
    } else {
      h4("Selected respondent")
    }
  })
  
  # Characteristics, recorded minutes, and the model's prediction for that person.
  output$respondent_table <- renderTable({
    person <- clicked()
    predicted <- predict(lm_model, newdata = person)
    tibble(
      Characteristic = c(
        "Survey year", "Diary day type", "Sex", "Respondent age",
        "Age of youngest household child", "Number of household children",
        "Employment status", "Education", "Spouse or partner present",
        "Recorded primary childcare (minutes)",
        "Model-predicted primary childcare (minutes)",
        "Residual (recorded minus predicted)"
      ),
      Value = c(
        as.character(person$year), as.character(person$day),
        as.character(person$sex), as.character(person$respondent_age),
        as.character(person$youngest_child_age),
        as.character(person$number_of_children),
        as.character(person$employment_status),
        as.character(person$education_level),
        as.character(person$spouse_partner_present),
        sprintf("%.0f", person$childcare_minutes),
        sprintf("%.0f", predicted),
        sprintf("%+.0f", person$childcare_minutes - predicted)
      )
    )
  })
  
  # Respondents in the selected year and day type for the zero-minutes tab.
  zero_data <- reactive({
    data <- filter(model_data, year == input$year)
    if (input$zero_day != "All days") {
      data <- filter(data, diary_weekend == input$zero_day)
    }
    data
  })
  
  # Share recording 0 minutes, by youngest-child age and sex.
  zero_summary <- reactive({
    zero_data() %>%
      group_by(youngest_child_age, sex) %>%
      summarise(n = n(), share = mean(zero), .groups = "drop") %>%
      mutate(
        std_error = sqrt(share * (1 - share) / n),
        lower = pmax(0, share - 1.96 * std_error),
        upper = pmin(1, share + 1.96 * std_error)
      )
  })
  
  output$zero_plot <- renderPlot({
    points <- zero_data()
    
    ggplot(zero_summary(), aes(youngest_child_age, share, colour = sex)) +
      geom_point(
        data = points, aes(age_jitter, zero_jitter, colour = sex),
        inherit.aes = FALSE, alpha = 0.2, size = 1.1
      ) +
      geom_line(aes(linetype = sex), linewidth = 1.2) +
      geom_pointrange(aes(ymin = lower, ymax = upper), size = 0.5) +
      facet_wrap(vars(sex)) +
      scale_colour_manual(values = sex_colours) +
      scale_linetype_manual(values = sex_lines) +
      scale_x_continuous(breaks = seq(0, 17, 2)) +
      scale_y_continuous(labels = scales::percent, breaks = seq(0, 1, 0.25)) +
      coord_cartesian(ylim = c(-0.08, 1.08)) +
      labs(
        x = "Age of youngest household child (years)",
        y = "Share recording 0 minutes",
        caption = sprintf(
          "Dots: %s respondents in %s. Top band = recorded 0 minutes; bottom band = recorded some childcare.",
          format(nrow(points), big.mark = ","), input$year
        )
      ) +
      app_theme +
      theme(legend.position = "none")
  })
}

shinyApp(ui, server)