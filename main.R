library(shiny)
library(ggplot2)
library(dplyr)
library(broom)
library(DT)
library(stats)
library(bslib)
library(htmltools)

generate_sample_data <- function(n = 1200, seed = 42) {
  set.seed(seed)
  diagnoses <- c("Pneumonia", "Fracture", "Cardiac", "Gastro", "Neuro")
  treatments <- c("Medication", "Surgery", "Physio", "Observation")
  d <- data.frame(
    patient_id = sprintf("P%04d", 1:n),
    age = sample(18:90, n, replace = TRUE),
    sex = sample(c("Male", "Female"), n, replace = TRUE),
    diagnosis = sample(diagnoses, n, replace = TRUE),
    treatment = sample(treatments, n, replace = TRUE),
    severity = runif(n, 1, 10),
    comorbidities = rpois(n, lambda = 1.2)
  )
  diag_effect <- setNames(c(5, 4, 7, 3.5, 8), diagnoses)
  treat_effect <- setNames(c(0, 3, 1.5, 0), treatments)
  d$length_of_stay <- round(
    2 + diag_effect[d$diagnosis] +
      treat_effect[d$treatment] +
      0.03 * (d$age - 50) +
      0.6 * d$severity +
      1.1 * d$comorbidities +
      rnorm(n, 0, 1.8),
    digits = 1
  )
  d$length_of_stay <- pmax(d$length_of_stay, 0.5)
  d$diagnosis <- factor(d$diagnosis)
  d$treatment <- factor(d$treatment)
  d$sex <- factor(d$sex)
  return(d)
}
sample_data <- generate_sample_data()

# ----------------------------
# UI – Modern, Clean, No Overview
# ----------------------------
ui <- page_sidebar(
  theme = bs_theme(
    version = 5,
    bootswatch = "flatly",
    primary = "#2c3e50",
    "font-size-base" = "1rem"
  ),
  title = tags$span(icon("hospital"), "Hospital Stay Predictor"),
  
  sidebar = sidebar(
    width = 340,
    class = "shadow-sm p-3",
    
    # Data
    card(
      card_header(tags$b(icon("database"), "Data")),
      fileInput("file", "Upload CSV", accept = ".csv"),
      downloadButton("downloadSample", "Sample Data", icon = icon("download")),
      style = "border-radius: 12px; margin-bottom: 1rem;"
    ),
    
    # Model Settings
    card(
      card_header(tags$b(icon("gears"), "Model")),
      checkboxInput("use_model", "Train model", TRUE),
      numericInput("alpha", "Confidence (%)", 95, 80, 99, 1),
      checkboxInput("transform", "Log-transform", FALSE),
      selectInput("covars", "Covariates",
                  choices = c("age","sex","diagnosis","treatment","severity","comorbidities"),
                  selected = c("age","diagnosis","treatment","severity","comorbidities"),
                  multiple = TRUE),
      style = "border-radius: 12px; margin-bottom: 1rem;"
    ),
    
    # Patient Input
    card(
      card_header(tags$b(icon("user-md"), "Patient")),
      numericInput("p_age", "Age", 55, 0, 120),
      selectInput("p_sex", "Sex", c("Male","Female"), "Male"),
      selectInput("p_diagnosis", "Diagnosis", levels(sample_data$diagnosis), levels(sample_data$diagnosis)[1]),
      selectInput("p_treatment", "Treatment", levels(sample_data$treatment), levels(sample_data$treatment)[1]),
      numericInput("p_severity", "Severity (1–10)", 5, 1, 10, 0.1),
      numericInput("p_comorb", "Comorbidities", 1, 0, 10),
      actionButton("predict_btn", "Predict Stay", icon("calculator"), class = "btn-primary w-100 mt-2"),
      style = "border-radius: 12px;"
    )
  ),
  
  # Main Content – Tabs (No Overview)
  navset_card_tab(
    height = "82vh",
    
    # === PREDICTION TAB – Modern & Engaging ===
    nav_panel("Prediction",
              layout_columns(
                col_widths = c(5, 7),
                
                # Left: Prediction Result Card
                card(
                  card_header(icon("bullseye"), "Prediction Result"),
                  uiOutput("pred_summary_card"),
                  br(),
                  verbatimTextOutput("pred_text"),
                  full_screen = TRUE
                ),
                
                # Right: Visualization
                card(
                  card_header(icon("chart-bar"), "Distribution & Prediction"),
                  plotOutput("pred_plot", height = "340px"),
                  full_screen = TRUE
                )
              )
    ),
    
    # === ANOVA & GROUP CI – Clean & Professional ===
    nav_panel("ANOVA & Group CI",
              layout_columns(
                col_widths = c(4, 8),
                
                # Left: Controls
                card(
                  card_header(icon("filter"), "ANOVA Settings"),
                  selectInput("anova_by", "Compare by", c("diagnosis", "treatment")),
                  actionButton("run_anova", "Run ANOVA", icon("play"), class = "btn-success w-100"),
                  br(), br(),
                  uiOutput("anova_status"),
                  full_screen = TRUE
                ),
                
                # Right: Results
                card(
                  card_header(icon("table"), "ANOVA Results"),
                  verbatimTextOutput("anova_out"),
                  conditionalPanel(
                    condition = "output.tukey_out != null",
                    hr(),
                    h6(icon("angle-double-right"), "Tukey Post-Hoc"),
                    verbatimTextOutput("tukey_out")
                  ),
                  full_screen = TRUE
                )
              ),
              
              hr(style = "border-top: 2px dashed #ccc;"),
              
              # Group CI Below
              card(
                card_header(icon("chart-line"), "Mean Stay by Diagnosis"),
                DTOutput("group_ci_table"),
                br(),
                plotOutput("group_ci_plot", height = "320px"),
                full_screen = TRUE
              )
    ),
    
    # Diagnostics
    nav_panel("Diagnostics",
              card(card_header("Data Preview"), DTOutput("data_table"), full_screen = TRUE),
              hr(),
              layout_columns(
                card(plotOutput("diag_plot1", height = "300px"), full_screen = TRUE),
                card(plotOutput("diag_plot2", height = "300px"), full_screen = TRUE)
              )
    ),
    
    # About
    nav_panel("About",
              card(
                card_header(icon("info-circle"), "About"),
                tags$ul(
                  tags$li("Linear regression with optional log-transform."),
                  tags$li("Confidence intervals via ", tags$code("predict.lm")),
                  tags$li("Upload CSV with: ", tags$code("age, sex, diagnosis, treatment, severity, comorbidities, length_of_stay"))
                ),
                full_screen = TRUE
              )
    )
  )
)

# ----------------------------
# Server
# ----------------------------
server <- function(input, output, session) {
  
  # Reactive: data (uploaded or sample)
  data_in <- reactive({
    req(input$use_model)
    if (is.null(input$file)) {
      df <- sample_data
    } else {
      df <- try(read.csv(input$file$datapath, stringsAsFactors = FALSE), silent = TRUE)
      if (inherits(df, "try-error")) {
        showNotification("Unable to read CSV - using sample data", type = "error")
        df <- sample_data
      } else {
        required <- c("age", "sex", "diagnosis", "treatment", "severity", "comorbidities", "length_of_stay")
        missing <- setdiff(required, names(df))
        if (length(missing) > 0) {
          showNotification(paste("Uploaded file missing:", paste(missing, collapse = ", "),
                                 "- using sample data instead."), type = "error", duration = 6)
          df <- sample_data
        } else {
          df$diagnosis <- factor(df$diagnosis)
          df$treatment <- factor(df$treatment)
          df$sex <- factor(df$sex)
        }
      }
    }
    return(df)
  })
  
  output$data_table <- renderDT({
    datatable(data_in(), options = list(pageLength = 8))
  })
  
  output$downloadSample <- downloadHandler(
    filename = function() "sample_hospital_stays.csv",
    content = function(file) {
      write.csv(sample_data, file, row.names = FALSE)
    }
  )
  
  # Reactive: build model
  model_fit <- reactive({
    df <- data_in()
    isolate({
      covs <- input$covars
      if (length(covs) == 0) covs <- c("age", "diagnosis", "treatment", "severity", "comorbidities")
      formula_str <- paste("length_of_stay ~", paste(covs, collapse = " + "))
      f <- as.formula(formula_str)
      if (input$transform) {
        df$length_of_stay <- pmax(df$length_of_stay, 0.01)
        m <- lm(log(length_of_stay) ~ ., data = model.frame(f, df))
        attr(m, "transformed") <- "log"
      } else {
        m <- lm(f, data = df)
        attr(m, "transformed") <- NULL
      }
      return(m)
    })
  })
  
  # Prediction reactive
  predict_result <- eventReactive(input$predict_btn, {
    req(model_fit())
    m <- model_fit()
    pdat <- data.frame(
      age = input$p_age,
      sex = factor(input$p_sex, levels = levels(sample_data$sex)),
      diagnosis = factor(input$p_diagnosis, levels = levels(sample_data$diagnosis)),
      treatment = factor(input$p_treatment, levels = levels(sample_data$treatment)),
      severity = input$p_severity,
      comorbidities = input$p_comorb
    )
    model_vars <- all.vars(formula(m))[-1]
    pdat <- pdat %>% select(any_of(model_vars))
    level <- input$alpha / 100
    preds <- try(predict(m, newdata = pdat, interval = "confidence", level = level), silent = TRUE)
    if (inherits(preds, "try-error")) {
      return(list(error = TRUE, message = as.character(preds)))
    } else {
      if (!is.null(attr(m, "transformed")) && attr(m, "transformed") == "log") {
        preds2 <- exp(as.data.frame(preds))
        colnames(preds2) <- c("fit", "lwr", "upr")
        preds2$fit <- round(preds2$fit, 2)
        preds2$lwr <- round(preds2$lwr, 2)
        preds2$upr <- round(preds2$upr, 2)
      } else {
        preds2 <- as.data.frame(preds)
        preds2 <- preds2 %>% mutate(across(everything(), ~ round(.x, 2)))
        colnames(preds2) <- c("fit", "lwr", "upr")
      }
      return(list(error = FALSE, preds = preds2, newdata = pdat, level = level))
    }
  })
  
  # NEW: Big, bold prediction summary
  output$pred_summary_card <- renderUI({
    pr <- predict_result()
    if (is.null(pr) || pr$error) {
      return(tags$div(
        tags$p(icon("info-circle"), "Click 'Predict Stay' to see results.", class = "text-muted")
      ))
    }
    
    fit <- pr$preds$fit
    lwr <- pr$preds$lwr
    upr <- pr$preds$upr
    level <- pr$level * 100
    
    tags$div(
      style = "text-align: center; padding: 1rem;",
      tags$h3(style = "margin: 0; color: #2c3e50;", sprintf("%.1f", fit), " days"),
      tags$p(style = "margin: 0.5rem 0; font-size: 0.9rem; color: #666;",
             sprintf("%.0f%% CI: %.1f – %.1f", level, lwr, upr)),
      tags$small(style = "color: #999;", "Based on current model")
    )
  })
  
  output$pred_text <- renderPrint({
    pr <- predict_result()
    if (is.null(pr)) {
      cat("Click 'Predict stay & CI' to get predictions.")
      return()
    }
    if (pr$error) {
      cat("Prediction error:\n", pr$message)
    } else {
      cat(sprintf("Predicted length of stay (%.1f%% CI):\n", pr$level * 100))
      print(pr$preds)
      cat("\nModel used:\n")
      print(formula(model_fit()))
    }
  })
  
  output$pred_plot <- renderPlot({
    pr <- predict_result()
    if (is.null(pr) || pr$error) return(NULL)
    df <- data_in()
    ggplot(df, aes(x = length_of_stay)) +
      geom_histogram(binwidth = 0.5, alpha = 0.6, fill = "#3498db") +
      geom_vline(xintercept = pr$preds$fit, linetype = "dashed", size = 1.2, color = "#e74c3c") +
      geom_vline(xintercept = pr$preds$lwr, linetype = "dotted", size = 1, color = "#e74c3c") +
      geom_vline(xintercept = pr$preds$upr, linetype = "dotted", size = 1, color = "#e74c3c") +
      labs(title = "Predicted Stay vs Hospital Data",
           subtitle = paste0("Pred = ", pr$preds$fit, " days (CI: ", pr$preds$lwr, " – ", pr$preds$upr, ")"),
           x = "Length of Stay (days)", y = "Count") +
      theme_minimal(base_size = 14)
  })
  
  # ANOVA and Tukey
  anova_res <- eventReactive(input$run_anova, {
    df <- data_in()
    by <- input$anova_by
    if (!by %in% c("diagnosis", "treatment")) return(NULL)
    a <- aov(length_of_stay ~ get(by), data = df)
    names(a$terms) <- NULL
    tuk <- try(TukeyHSD(a), silent = TRUE)
    list(aov = a, tukey = tuk, by = by)
  })
  
  output$anova_out <- renderPrint({
    res <- anova_res()
    if (is.null(res)) return("Run ANOVA by selecting 'ANOVA by' and clicking 'Run ANOVA'.")
    print(summary(res$aov))
  })
  
  output$tukey_out <- renderPrint({
    res <- anova_res()
    if (is.null(res)) return(NULL)
    if (inherits(res$tukey, "try-error")) {
      return("Tukey HSD failed / not applicable.")
    } else {
      print(res$tukey)
    }
  })
  
  # NEW: ANOVA Status Badge
  output$anova_status <- renderUI({
    res <- anova_res()
    if (is.null(res)) {
      return(tags$span(icon("circle"), " Ready", class = "text-muted"))
    }
    pval <- summary(res$aov)[[1]][["Pr(>F)"]][1]
    if (is.na(pval)) pval <- 1
    if (pval < 0.05) {
      tags$span(icon("check-circle"), " Significant", class = "text-success font-weight-bold")
    } else {
      tags$span(icon("times-circle"), " Not significant", class = "text-warning")
    }
  })
  
  # Group mean + t-based CI per diagnosis
  group_ci <- reactive({
    df <- data_in()
    groups <- df %>% group_by(diagnosis) %>%
      summarize(n = n(),
                mean = mean(length_of_stay),
                sd = sd(length_of_stay),
                .groups = "drop") %>%
      mutate(se = sd / sqrt(n),
             alpha = 1 - input$alpha/100,
             tval = qt(1 - alpha/2, df = n - 1),
             lwr = mean - tval * se,
             upr = mean + tval * se) %>%
      mutate(mean = round(mean, 2), lwr = round(lwr, 2), upr = round(upr, 2))
    return(groups)
  })
  
  output$group_ci_table <- renderDT({
    datatable(group_ci(), options = list(pageLength = 10))
  })
  
  output$group_ci_plot <- renderPlot({
    g <- group_ci()
    ggplot(g, aes(x = diagnosis, y = mean)) +
      geom_point(size = 4, color = "#2c3e50") +
      geom_errorbar(aes(ymin = lwr, ymax = upr), width = 0.3, color = "#3498db") +
      labs(title = paste0("Mean Stay & ", input$alpha, "% CI by Diagnosis"),
           y = "Mean Length of Stay (days)", x = "") +
      theme_minimal(base_size = 14) +
      theme(axis.text.x = element_text(angle = 30, hjust = 1))
  })
  
  # Diagnostics plots
  output$diag_plot1 <- renderPlot({
    m <- model_fit()
    if (is.null(m)) return(NULL)
    plot(m, which = 1)
  })
  output$diag_plot2 <- renderPlot({
    m <- model_fit()
    if (is.null(m)) return(NULL)
    plot(m, which = 2)
  })
}

# ----------------------------
# Run the app
# ----------------------------
shinyApp(ui = ui, server = server)