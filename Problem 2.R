  install.packages("MVN") 
  library(MVN)
  data <- read_csv("SAP-4000.csv")
  
  data <- data %>%
    rename(HoursStudiedPerWeek = `HoursStudied/Week`,
           Attendance = `Attendance(%)`)
    
  model <- lm(Exam_Score ~ HoursStudiedPerWeek + Attendance, data = data)
  summary(model)
  
  
  selected_data <- data[, c("Exam_Score", "HoursStudiedPerWeek", "Attendance")]
  
  # Run MVN Test
  mvn_result <- mvn(data = selected_data, mvn_test = "energy",B =400)
  
  # View results
  print(mvn_result)
  
  
  anova(model)
  
  
  
  par(mfrow = c(2, 2))  # for 4 plots in one window
  plot(model)
  
  hist(resid(model), main = "Histogram of Residuals", xlab = "Residuals")
  
  # Shapiro-Wilk test for normality
  shapiro.test(resid(model))
