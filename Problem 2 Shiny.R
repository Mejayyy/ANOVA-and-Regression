# =============================================================================
# INTERACTIVE LINEAR REGRESSION ANALYSIS - SHINY APPLICATION
# SAP-4000 Dataset: Predicting Exam Scores
# =============================================================================

# Load required libraries
library(shiny)
library(shinydashboard)
library(DT)
library(plotly)
library(readr)
library(dplyr)
library(MVN)
library(e1071)

# =============================================================================
# DATA PREPARATION AND MODEL FITTING
# =============================================================================

# Load and prepare data from CSV file
data <- read_csv("SAP-4000.csv")
data <- data %>%
  rename(HoursStudiedPerWeek = `HoursStudied/Week`,
         Attendance = `Attendance(%)`)

# Fit linear regression model
model <- lm(Exam_Score ~ HoursStudiedPerWeek + Attendance, data = data)

# Prepare data for MVN test
selected_data <- data[, c("Exam_Score", "HoursStudiedPerWeek", "Attendance")]

# Run MVN test
mvn_result <- mvn(data = selected_data, mvn_test = "energy", B = 400)

# Run ANOVA
anova_result <- anova(model)

# Shapiro-Wilk test
shapiro_result <- shapiro.test(resid(model))

# =============================================================================
# SHINY UI
# =============================================================================

ui <- dashboardPage(
  dashboardHeader(title = "Linear Regression Analysis: SAP-4000 Dataset"),
  
  dashboardSidebar(
    sidebarMenu(
      menuItem("Model Summary", tabName = "summary", icon = icon("chart-line")),
      menuItem("MVN Test", tabName = "mvn", icon = icon("cube")),
      menuItem("ANOVA Table", tabName = "anova", icon = icon("table")),
      menuItem("Diagnostic Plots", tabName = "plots", icon = icon("chart-area")),
      menuItem("Residuals Histogram", tabName = "histogram", icon = icon("chart-bar")),
      menuItem("Shapiro-Wilk Test", tabName = "shapiro", icon = icon("check-circle"))
    )
  ),
  
  dashboardBody(
    tags$head(
      tags$style(HTML("
        .content-wrapper, .right-side {
          background-color: #f4f4f4;
        }
        .box {
          margin-bottom: 20px;
        }
        .nav-tabs-custom > .nav-tabs > li.active {
          border-top-color: #3c8dbc;
        }
      "))
    ),
    
    tabItems(
      # Tab 1: Model Summary
      tabItem(tabName = "summary",
              fluidRow(
                box(
                  title = "Linear Regression Model Summary", 
                  status = "primary", 
                  solidHeader = TRUE,
                  width = 12,
                  verbatimTextOutput("model_summary")
                )
              ),
              fluidRow(
                box(
                  title = "Model Information",
                  status = "info",
                  solidHeader = TRUE,
                  width = 6,
                  h4("Model Equation:"),
                  withMathJax("$$\\text{Exam Score} = \\beta_0 + \\beta_1 \\times \\text{Hours Studied} + \\beta_2 \\times \\text{Attendance} + \\epsilon$$"),
                  br(),
                  h4("Key Statistics:"),
                  tableOutput("model_stats")
                ),
                box(
                  title = "Variable Descriptions",
                  status = "success",
                  solidHeader = TRUE,
                  width = 6,
                  h4("Variables:"),
                  tags$ul(
                    tags$li(strong("Exam_Score:"), "Student exam performance (0-100)"),
                    tags$li(strong("HoursStudiedPerWeek:"), "Weekly study hours (0-16)"),
                    tags$li(strong("Attendance:"), "Class attendance percentage (50-100%)")
                  ),
                  br(),
                  h4("Sample Size:"),
                  paste("n =", nrow(data), "students")
                )
              )
      ),
      
      # Tab 2: MVN Test Results
      tabItem(tabName = "mvn",
              fluidRow(
                box(
                  title = "Multivariate Normality Test Results",
                  status = "primary",
                  solidHeader = TRUE,
                  width = 12,
                  h3("Multivariate Normality"),
                  DT::dataTableOutput("mvn_multivariate"),
                  br(),
                  h3("Univariate Normality Tests"),
                  DT::dataTableOutput("mvn_univariate"),
                  br(),
                  h3("Descriptive Statistics"),
                  DT::dataTableOutput("mvn_descriptives")
                )
              )
      ),
      
      # Tab 3: ANOVA Table
      tabItem(tabName = "anova",
              fluidRow(
                box(
                  title = "Analysis of Variance (ANOVA) Table",
                  status = "primary",
                  solidHeader = TRUE,
                  width = 12,
                  h3("ANOVA Results"),
                  DT::dataTableOutput("anova_table")
                )
              )
      ),
      
      # Tab 4: Diagnostic Plots
      tabItem(tabName = "plots",
              fluidRow(
                box(
                  title = "Model Diagnostic Plots",
                  status = "primary",
                  solidHeader = TRUE,
                  width = 12,
                  plotOutput("diagnostic_plots", height = "600px")
                )
              )
      ),
      
      # Tab 5: Residuals Histogram
      tabItem(tabName = "histogram",
              fluidRow(
                box(
                  title = "Distribution of Residuals",
                  status = "primary",
                  solidHeader = TRUE,
                  width = 12,
                  plotOutput("residuals_hist", height = "500px")
                )
              ),
              fluidRow(
                box(
                  title = "Residual Statistics",
                  status = "info",
                  solidHeader = TRUE,
                  width = 12,
                  tableOutput("residual_stats")
                )
              )
      ),
      
      # Tab 6: Shapiro-Wilk Test
      tabItem(tabName = "shapiro",
              fluidRow(
                box(
                  title = "Shapiro-Wilk Normality Test",
                  status = "primary",
                  solidHeader = TRUE,
                  width = 12,
                  h3("Test Results"),
                  verbatimTextOutput("shapiro_output")
                )
              )
      )
    )
  )
)

# =============================================================================
# SHINY SERVER
# =============================================================================

server <- function(input, output, session) {
  
  # Tab 1: Model Summary
  output$model_summary <- renderPrint({
    summary(model)
  })
  
  output$model_stats <- renderTable({
    model_sum <- summary(model)
    data.frame(
      Statistic = c("Multiple R²", "Adjusted R²", "F-statistic", "p-value", "Residual Std Error"),
      Value = c(
        round(model_sum$r.squared, 4),
        round(model_sum$adj.r.squared, 4),
        round(model_sum$fstatistic[1], 2),
        "< 2.2e-16",
        round(model_sum$sigma, 3)
      )
    )
  }, striped = TRUE, hover = TRUE)
  
  # Tab 2: MVN Test Results
  output$mvn_multivariate <- DT::renderDataTable({
    tryCatch({
      mvn_multi <- mvn_result$multivariateNormality
      DT::datatable(mvn_multi, options = list(dom = 't', pageLength = 5))
    }, error = function(e) {
      data.frame(Error = "Unable to display multivariate normality results")
    })
  })
  
  output$mvn_univariate <- DT::renderDataTable({
    tryCatch({
      mvn_uni <- mvn_result$univariateNormality
      DT::datatable(mvn_uni, options = list(dom = 't', pageLength = 10))
    }, error = function(e) {
      data.frame(Error = "Unable to display univariate normality results")
    })
  })
  
  output$mvn_descriptives <- DT::renderDataTable({
    tryCatch({
      mvn_desc <- mvn_result$descriptives
      numeric_cols <- names(mvn_desc)[sapply(mvn_desc, is.numeric)]
      
      dt <- DT::datatable(mvn_desc, options = list(dom = 't', pageLength = 10))
      
      if(length(numeric_cols) > 0) {
        dt <- dt %>% DT::formatRound(columns = numeric_cols, digits = 3)
      }
      
      dt
    }, error = function(e) {
      data.frame(Error = paste("Unable to display descriptive statistics:", e$message))
    })
  })
  
  # Tab 3: ANOVA Table
  output$anova_table <- DT::renderDataTable({
    anova_df <- data.frame(
      Source = rownames(anova_result),
      Df = anova_result$Df,
      Sum_Sq = round(anova_result$`Sum Sq`, 0),
      Mean_Sq = round(anova_result$`Mean Sq`, 0),
      F_value = round(anova_result$`F value`, 2),
      p_value = ifelse(is.na(anova_result$`Pr(>F)`), "-", 
                       ifelse(anova_result$`Pr(>F)` < 2.2e-16, "< 2.2e-16", 
                              format(anova_result$`Pr(>F)`, scientific = TRUE, digits = 3)))
    )
    DT::datatable(anova_df, options = list(dom = 't', pageLength = 10)) %>%
      DT::formatStyle('p_value', backgroundColor = DT::styleEqual("< 2.2e-16", "lightgreen"))
  })
  
  # Tab 4: Diagnostic Plots
  output$diagnostic_plots <- renderPlot({
    par(mfrow = c(2, 2))
    plot(model)
  })
  
  # Tab 5: Residuals Histogram
  output$residuals_hist <- renderPlot({
    residuals <- resid(model)
    hist(residuals, 
         breaks = 50,
         main = "Histogram of Residuals",
         xlab = "Residuals",
         ylab = "Frequency",
         col = "lightblue",
         border = "white")
    
    x <- seq(min(residuals), max(residuals), length = 100)
    y <- dnorm(x, mean = mean(residuals), sd = sd(residuals))
    y <- y * length(residuals) * (max(residuals) - min(residuals)) / 50
    lines(x, y, col = "red", lwd = 2)
    
    legend("topright", legend = c("Observed", "Normal Curve"), 
           col = c("lightblue", "red"), lwd = c(1, 2))
  })
  
  output$residual_stats <- renderTable({
    residuals <- resid(model)
    data.frame(
      Statistic = c("Mean", "Std Dev", "Min", "Max", "Skewness", "Kurtosis"),
      Value = c(
        round(mean(residuals), 4),
        round(sd(residuals), 4),
        round(min(residuals), 4),
        round(max(residuals), 4),
        round(e1071::skewness(residuals), 4),
        round(e1071::kurtosis(residuals), 4)
      )
    )
  }, striped = TRUE, hover = TRUE)
  
  # Tab 6: Shapiro-Wilk Test
  output$shapiro_output <- renderPrint({
    shapiro_result
  })
}

# =============================================================================
# RUN THE APPLICATION
# =============================================================================

shinyApp(ui = ui, server = server)