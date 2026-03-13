library(shiny)
library(shinydashboard)
library(readr)
library(dplyr)
library(ggplot2)
library(DT)

# Define UI
ui <- dashboardPage(
  dashboardHeader(title = "Statistical Analysis Dashboard"),
  
  dashboardSidebar(
    sidebarMenu(
      menuItem("Sample Sizes & Interaction", tabName = "tab1", icon = icon("chart-bar")),
      menuItem("Bartlett Test", tabName = "tab2", icon = icon("calculator")),
      menuItem("ANOVA Results", tabName = "tab3", icon = icon("table")),
      menuItem("ANOVA Assumptions", tabName = "tab4", icon = icon("chart-line")),
      menuItem("Post-hoc Analysis", tabName = "tab5", icon = icon("search")),
      menuItem("Permutation Test", tabName = "tab6", icon = icon("random"))
    )
  ),
  
  dashboardBody(
    tabItems(
      # Tab 1: Sample Sizes and Interaction Plot
      tabItem(tabName = "tab1",
              fluidRow(
                box(title = "Sample Sizes per Group", status = "primary", solidHeader = TRUE, width = 12,
                    DT::dataTableOutput("group_sizes_table")
                )
              ),
              fluidRow(
                box(title = "Group Statistics", status = "primary", solidHeader = TRUE, width = 12,
                    DT::dataTableOutput("group_stats_table")
                )
              ),
              fluidRow(
                box(title = "Interaction Plot: Region × Parent Education", status = "primary", solidHeader = TRUE, width = 12,
                    plotOutput("interaction_plot", height = "500px")
                )
              )
      ),
      
      # Tab 2: Bartlett Test
      tabItem(tabName = "tab2",
              fluidRow(
                box(title = "Custom Bartlett Test Results", status = "primary", solidHeader = TRUE, width = 6,
                    verbatimTextOutput("custom_bartlett")
                ),
                box(title = "Built-in Bartlett Test Results", status = "primary", solidHeader = TRUE, width = 6,
                    verbatimTextOutput("builtin_bartlett")
                )
              )
      ),
      
      # Tab 3: ANOVA Results
      tabItem(tabName = "tab3",
              fluidRow(
                box(title = "Two-Way ANOVA Results", status = "primary", solidHeader = TRUE, width = 12,
                    verbatimTextOutput("anova_results")
                )
              )
      ),
      
      # Tab 4: ANOVA Assumptions
      tabItem(tabName = "tab4",
              fluidRow(
                box(title = "Shapiro-Wilk Test for Normality of Residuals", status = "primary", solidHeader = TRUE, width = 12,
                    verbatimTextOutput("shapiro_test")
                )
              ),
              fluidRow(
                box(title = "ANOVA Diagnostic Plots", status = "primary", solidHeader = TRUE, width = 12,
                    plotOutput("diagnostic_plots", height = "600px")
                )
              )
      ),
      
      # Tab 5: Post-hoc Analysis
      tabItem(tabName = "tab5",
              fluidRow(
                box(title = "Pairwise t-test Results", status = "primary", solidHeader = TRUE, width = 12,
                    verbatimTextOutput("pairwise_results")
                )
              )
      ),
      
      # Tab 6: Permutation Test
      tabItem(tabName = "tab6",
              fluidRow(
                box(title = "Standard t-test Results", status = "primary", solidHeader = TRUE, width = 6,
                    verbatimTextOutput("t_test_results")
                ),
                box(title = "Permutation Test Results", status = "primary", solidHeader = TRUE, width = 6,
                    verbatimTextOutput("permutation_results")
                )
              ),
              fluidRow(
                box(title = "Permutation Distribution", status = "primary", solidHeader = TRUE, width = 12,
                    plotOutput("permutation_plot", height = "500px")
                )
              )
      )
    )
  )
)

# Define Server
server <- function(input, output, session) {
  
  # Load and process data
  data_processed <- reactive({
    # Read the data
    data_raw <- read_csv("SAP-4000.csv")
    
    # Process the data
    data <- data_raw %>%
      select(
        Region = Region,
        Parent_Education = `Parent Education`,
        Exam_Score = `Exam_Score`
      ) %>%
      filter(!is.na(Region) & !is.na(Parent_Education) & !is.na(Exam_Score)) %>%
      mutate(
        Region = factor(Region),
        Parent_Education = factor(Parent_Education, 
                                  levels = c("None", "Primary", "Secondary", "Tertiary"))
      )
    
    return(data)
  })
  
  # Custom Bartlett test function
  bartlett_custom <- function(data_list) {
    n_i <- sapply(data_list, length)
    s2_i <- sapply(data_list, var)
    
    n <- sum(n_i)
    r <- length(data_list)
    s2_pooled <- sum((n_i - 1) * s2_i) / (n - r)
    
    numerator <- (n - r) * log(s2_pooled) - sum((n_i - 1) * log(s2_i))
    denominator <- 1 + (1 / (3 * (r - 1))) * (sum(1 / (n_i - 1)) - 1 / (n - r))
    K2 <- numerator / denominator
    df <- r - 1
    p_value <- 1 - pchisq(K2, df)
    
    return(list(
      statistic = K2,
      df = df,
      p_value = p_value
    ))
  }
  
  # Permutation test function
  permutation_test <- function(x, y, n_perm = 10000) {
    obs_diff <- mean(x) - mean(y)
    combined <- c(x, y)
    n1 <- length(x)
    n_total <- length(combined)
    
    perm_diffs <- replicate(n_perm, {
      shuffled <- sample(combined)
      new_x <- shuffled[1:n1]
      new_y <- shuffled[(n1+1):n_total]
      mean(new_x) - mean(new_y)
    })
    
    p_value <- mean(abs(perm_diffs) >= abs(obs_diff))
    
    return(list(
      observed_diff = obs_diff,
      p_value = p_value,
      perm_diffs = perm_diffs
    ))
  }
  
  # Tab 1 outputs
  output$group_sizes_table <- DT::renderDataTable({
    data <- data_processed()
    group_sizes <- table(data$Region, data$Parent_Education)
    as.data.frame.matrix(group_sizes)
  }, options = list(pageLength = 10))
  
  output$group_stats_table <- DT::renderDataTable({
    data <- data_processed()
    group_stats <- data %>%
      group_by(Region, Parent_Education) %>%
      summarise(
        n = n(),
        mean = round(mean(Exam_Score), 3),
        sd = round(sd(Exam_Score), 3),
        .groups = 'drop'
      )
    group_stats
  }, options = list(pageLength = 10))
  
  output$interaction_plot <- renderPlot({
    data <- data_processed()
    group_stats <- data %>%
      group_by(Region, Parent_Education) %>%
      summarise(
        n = n(),
        mean = mean(Exam_Score),
        sd = sd(Exam_Score),
        .groups = 'drop'
      )
    
    ggplot(group_stats, aes(x = Parent_Education, y = mean, color = Region, group = Region)) +
      geom_line(size = 1.2) +
      geom_point(size = 3) +
      labs(title = "Interaction Plot: Region × Parent Education",
           x = "Parent Education Level",
           y = "Mean Exam Score",
           color = "Region") +
      theme_minimal() +
      theme(plot.title = element_text(hjust = 0.5))
  })
  
  # Tab 2 outputs
  output$custom_bartlett <- renderText({
    data <- data_processed()
    data_groups <- split(data$Exam_Score, 
                         interaction(data$Region, data$Parent_Education))
    custom_result <- bartlett_custom(data_groups)
    
    paste("Custom Bartlett Test Results:\n",
          "K² statistic:", round(custom_result$statistic, 4), "\n",
          "Degrees of freedom:", custom_result$df, "\n",
          "P-value:", round(custom_result$p_value, 4))
  })
  
  output$builtin_bartlett <- renderText({
    data <- data_processed()
    builtin_result <- bartlett.test(Exam_Score ~ interaction(Region, Parent_Education), 
                                    data = data)
    
    paste("Built-in Bartlett Test Results:\n",
          "Bartlett's K-squared:", round(builtin_result$statistic, 4), "\n",
          "df:", builtin_result$parameter, "\n",
          "p-value:", round(builtin_result$p.value, 4))
  })
  
  # Tab 3 outputs
  output$anova_results <- renderPrint({
    data <- data_processed()
    anova_model <- aov(Exam_Score ~ Region * Parent_Education, data = data)
    summary(anova_model)
  })
  
  # Tab 4 outputs
  output$shapiro_test <- renderPrint({
    data <- data_processed()
    anova_model <- aov(Exam_Score ~ Region * Parent_Education, data = data)
    shapiro.test(residuals(anova_model))
  })
  
  output$diagnostic_plots <- renderPlot({
    data <- data_processed()
    anova_model <- aov(Exam_Score ~ Region * Parent_Education, data = data)
    par(mfrow = c(2, 2))
    plot(anova_model)
  })
  
  # Tab 5 outputs
  output$pairwise_results <- renderPrint({
    data <- data_processed()
    pairwise.t.test(data$Exam_Score, 
                    interaction(data$Region, data$Parent_Education))
  })
  
  # Tab 6 outputs
  output$t_test_results <- renderText({
    data <- data_processed()
    group1 <- data$Exam_Score[data$Region == "Rural" & data$Parent_Education == "None"]
    group2 <- data$Exam_Score[data$Region == "Rural" & data$Parent_Education == "Primary"]
    
    t_test_result <- t.test(group1, group2)
    
    paste("Standard t-test (Rural+None vs Rural+Primary):\n",
          "t-statistic:", round(t_test_result$statistic, 4), "\n",
          "p-value:", round(t_test_result$p.value, 4))
  })
  
  output$permutation_results <- renderText({
    data <- data_processed()
    group1 <- data$Exam_Score[data$Region == "Rural" & data$Parent_Education == "None"]
    group2 <- data$Exam_Score[data$Region == "Rural" & data$Parent_Education == "Primary"]
    
    perm_result <- permutation_test(group1, group2)
    
    paste("Permutation test (Rural+None vs Rural+Primary):\n",
          "Observed difference:", round(perm_result$observed_diff, 4), "\n",
          "Permutation p-value:", round(perm_result$p_value, 4))
  })
  
  output$permutation_plot <- renderPlot({
    data <- data_processed()
    group1 <- data$Exam_Score[data$Region == "Rural" & data$Parent_Education == "None"]
    group2 <- data$Exam_Score[data$Region == "Rural" & data$Parent_Education == "Primary"]
    
    perm_result <- permutation_test(group1, group2)
    
    hist(perm_result$perm_diffs, 
         breaks = 50, 
         main = "Permutation Distribution of Mean Differences",
         xlab = "Difference in Means",
         col = "lightblue",
         border = "white")
    abline(v = perm_result$observed_diff, col = "red", lwd = 2, lty = 2)
    abline(v = -perm_result$observed_diff, col = "red", lwd = 2, lty = 2)
    legend("topright", 
           legend = c("Observed Difference", "Null Distribution"), 
           col = c("red", "lightblue"),
           lty = c(2, 1), lwd = c(2, 1))
  })
}

# Run the application
shinyApp(ui = ui, server = server)