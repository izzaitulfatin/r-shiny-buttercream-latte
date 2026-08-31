
# r-shiny-buttercream-lattelibrary(shiny)
library(bslib)
library(tidyverse)
library(DT)
library(readxl)

# ==========================================
# 1. USER INTERFACE (UI)
# ==========================================
ui <- navbarPage(
  title = "Statistical Analysis Dashboard",
  theme = bs_theme(bootswatch = "flatly"),
  
  # Module 1: Data Input & Management
  tabPanel("Data Input",
           sidebarLayout(
             sidebarPanel(
               h4("Upload Your Data"),
               fileInput("file", "Choose File (.csv or .xlsx)", 
                         accept = c(".csv", ".xlsx")),
               hr(),
               h4("Dataset Information"),
               uiOutput("data_info_summary")
             ),
             mainPanel(
               h3("Data Preview"),
               tabsetPanel(
                 tabPanel("Table View", DTOutput("preview_table")),
                 tabPanel("Structure", DTOutput("data_structure")),
                 tabPanel("Summary", DTOutput("data_summary"))
               )
             )
           )
  ),
  
  # Module 2: Descriptive Statistics Engine
  tabPanel("Descriptive Stats",
           sidebarLayout(
             sidebarPanel(
               selectInput("desc_var", "Select Variable:", choices = NULL),
               helpText("Quantitative variables show statistical metrics. Categorical variables display frequency tables.")
             ),
             mainPanel(
               h4("Variable Metrics Table"),
               DTOutput("desc_metrics_table"),
               hr(),
               h4("Frequency Breakdown"),
               DTOutput("freq_table")
             )
           )
  ),
  
  # Module 3: Dynamic Data Visualization
  tabPanel("Visualization",
           sidebarLayout(
             sidebarPanel(
               selectInput("viz_var", "Select Primary Variable (X):", choices = NULL),
               selectInput("viz_var_y", "Select Secondary Variable (Y - Optional for Line/Box/Dot):", choices = c("None", "")),
               radioButtons("plot_type", "Plot Type:", 
                            choices = c("Histogram", "Density Curve", "Bar Chart", "Pie Chart", "Line Chart", "Box Plot", "Dot Plot")),
               conditionalPanel(
                 condition = "input.plot_type == 'Histogram'",
                 sliderInput("bin_width", "Number of Bins:", min = 5, max = 50, value = 15)
               )
             ),
             mainPanel(
               plotOutput("dist_plot", height = "500px")
             )
           )
  ),
  
  # Module 4: Automated Hypothesis Testing
  tabPanel("Hypothesis Tests",
           sidebarLayout(
             sidebarPanel(
               radioButtons("sample_type", "Sample Paradigm:", 
                            choices = c("One-Sample", "Two-Sample")),
               selectInput("hyp_var1", "Variable 1 (Quantitative):", choices = NULL),
               conditionalPanel(
                 condition = "input.sample_type == 'Two-Sample'",
                 selectInput("hyp_var2", "Variable 2 (Quantitative):", choices = NULL)
               ),
               numericInput("mu_val", "Hypothesized Mean (mu):", value = 0),
               radioButtons("test_type", "Test Selection:", 
                            choices = c("T-Test", "Z-Test"))
             ),
             mainPanel(
               h4("Hypothesis Test Summary"),
               DTOutput("hyp_output_table")
             )
           )
  ),
  
  # Module 5: Relationship Modeling & Regression
  tabPanel("Regression",
           sidebarLayout(
             sidebarPanel(
               selectInput("reg_y", "Response Variable (Y):", choices = NULL),
               selectInput("reg_x", "Predictor Variable (X):", choices = NULL),
               radioButtons("corr_method", "Correlation Method:", 
                            choices = c("pearson", "spearman"))
             ),
             mainPanel(
               h4("Correlation Metric"),
               DTOutput("corr_table"),
               hr(),
               h4("Fitted Linear Model Equation"),
               uiOutput("reg_equation"),
               hr(),
               h4("Regression Coefficients Table"),
               DTOutput("reg_summary_table"),
               hr(),
               h4("Diagnostic Residual Plots"),
               plotOutput("residual_plots")
             )
           )
  ),
  
  # Module 6: User Guide
  tabPanel("User Guide",
           fluidRow(
             column(12,
                    h3("Application Operating Manual"),
                    p("Welcome to the Statistical Analysis Dashboard! Follow these instructions to operate the app:"),
                    tags$ol(
                      tags$li(tags$b("Data Input:"), " Upload a CSV or XLSX file to unlock all analytical modules."),
                      tags$li(tags$b("Descriptive Stats:"), " Choose variables to inspect central tendency, dispersion, or frequency counts."),
                      tags$li(tags$b("Visualization:"), " Generate interactive plots (Histogram, Density, Bar, Pie, Line, Box Plot, Dot Plot) with dynamic settings."),
                      tags$li(tags$b("Hypothesis Tests:"), " Run automated inferential tests by toggling between sample paradigms and test specifications."),
                      tags$li(tags$b("Regression:"), " Fit simple linear regression models to view coefficients, mathematical equations, and residual diagnostic plots.")
                    )
             )
           )
  )
)

# ==========================================
# 2. SERVER LOGIC
# ==========================================
server <- function(input, output, session) {
  
  # Reactive file reader
  data_input <- reactive({
    req(input$file)
    ext <- tools::file_ext(input$file$name)
    if (ext == "csv") {
      read.csv(input$file$datapath)
    } else if (ext == "xlsx") {
      readxl::read_excel(input$file$datapath)
    }
  })
  
  # Dynamic dropdown updater
  observeEvent(data_input(), {
    df <- data_input()
    vars <- colnames(df)
    updateSelectInput(session, "desc_var", choices = vars)
    updateSelectInput(session, "viz_var", choices = vars)
    updateSelectInput(session, "viz_var_y", choices = c("None", vars))
    updateSelectInput(session, "hyp_var1", choices = vars)
    updateSelectInput(session, "hyp_var2", choices = vars)
    updateSelectInput(session, "reg_y", choices = vars)
    updateSelectInput(session, "reg_x", choices = vars)
  })
  
  # --- Module 1 Outputs ---
  output$preview_table <- renderDT({
    datatable(data_input(), options = list(pageLength = 8, scrollX = TRUE), rownames = FALSE)
  })
  
  output$data_info_summary <- renderUI({
    df <- data_input()
    HTML(paste0("<b>Total Rows:</b> ", nrow(df), "<br><b>Total Columns:</b> ", ncol(df)))
  })
  
  output$data_structure <- renderDT({
    df <- data_input()
    struct_df <- data.frame(
      Column = names(df),
      Data_Type = sapply(df, class),
      Sample_Values = sapply(df, function(x) paste(head(x, 3), collapse = ", "))
    )
    datatable(struct_df, options = list(dom = 't', pageLength = 15), rownames = FALSE)
  })
  
  output$data_summary <- renderDT({
    df <- data_input()
    summary_list <- lapply(names(df), function(col) {
      vals <- df[[col]]
      if (is.numeric(vals)) {
        data.frame(
          Column = col,
          Type = "Numeric",
          Min = round(min(vals, na.rm = TRUE), 2),
          Mean = round(mean(vals, na.rm = TRUE), 2),
          Max = round(max(vals, na.rm = TRUE), 2),
          Missing = sum(is.na(vals))
        )
      } else {
        data.frame(
          Column = col,
          Type = "Categorical",
          Min = NA, Mean = NA, Max = NA,
          Missing = sum(is.na(vals))
        )
      }
    })
    datatable(do.call(rbind, summary_list), options = list(dom = 't', pageLength = 15), rownames = FALSE)
  })
  
  # --- Module 2 Outputs ---
  output$desc_metrics_table <- renderDT({
    req(input$desc_var)
    var_data <- data_input()[[input$desc_var]]
    
    if (is.numeric(var_data)) {
      metrics <- data.frame(
        Metric = c("Mean", "Median", "Standard Deviation", "IQR", "Minimum", "Maximum"),
        Value = round(c(
          mean(var_data, na.rm = TRUE),
          median(var_data, na.rm = TRUE),
          sd(var_data, na.rm = TRUE),
          IQR(var_data, na.rm = TRUE),
          min(var_data, na.rm = TRUE),
          max(var_data, na.rm = TRUE)
        ), 4)
      )
      datatable(metrics, options = list(dom = 't'), rownames = FALSE)
    } else {
      data.frame(Status = "Selected variable is categorical. View Frequency Breakdown below.") %>%
        datatable(options = list(dom = 't'), rownames = FALSE)
    }
  })
  
  output$freq_table <- renderDT({
    req(input$desc_var)
    var_data <- data_input()[[input$desc_var]]
    if (!is.numeric(var_data)) {
      df_freq <- as.data.frame(table(Category = var_data))
      df_freq$Percentage <- round((df_freq$Freq / sum(df_freq$Freq)) * 100, 2)
      datatable(df_freq, options = list(dom = 't', pageLength = 10), rownames = FALSE)
    }
  })
  
  # --- Module 3 Outputs ---
  output$dist_plot <- renderPlot({
    req(input$viz_var)
    df <- data_input()
    x_name <- input$viz_var
    y_name <- input$viz_var_y
    x_data <- df[[x_name]]
    
    p <- ggplot(df, aes_string(x = x_name)) + theme_minimal(base_size = 14)
    
    if (input$plot_type == "Histogram" && is.numeric(x_data)) {
      p <- p + geom_histogram(bins = input$bin_width, fill = "#3498db", color = "white") +
        labs(title = paste("Histogram of", x_name), y = "Count")
      
    } else if (input$plot_type == "Density Curve" && is.numeric(x_data)) {
      p <- p + geom_density(fill = "#e74c3c", alpha = 0.5) +
        labs(title = paste("Density Plot of", x_name), y = "Density")
      
    } else if (input$plot_type == "Bar Chart") {
      p <- p + geom_bar(fill = "#2ecc71") +
        labs(title = paste("Bar Chart of", x_name), y = "Count")
      
    } else if (input$plot_type == "Pie Chart") {
      df_counts <- df %>% count(across(all_of(x_name)))
      p <- ggplot(df_counts, aes_string(x = "''", y = "n", fill = x_name)) +
        geom_bar(stat = "identity", width = 1) +
        coord_polar("y", start = 0) +
        theme_void(base_size = 14) +
        labs(title = paste("Pie Chart of", x_name))
      
    } else if (input$plot_type == "Line Chart") {
      if (y_name != "None" && y_name != "") {
        p <- ggplot(df, aes_string(x = x_name, y = y_name)) +
          geom_line(color = "#9b59b6", size = 1) + geom_point(color = "#8e44ad") +
          labs(title = paste("Line Chart of", y_name, "vs", x_name))
      } else {
        p <- ggplot(df, aes_string(x = seq_along(x_data), y = x_name)) +
          geom_line(color = "#9b59b6", size = 1) +
          labs(title = paste("Index Line Chart of", x_name), x = "Index")
      }
      
    } else if (input$plot_type == "Box Plot") {
      if (y_name != "None" && y_name != "" && is.numeric(df[[y_name]])) {
        p <- ggplot(df, aes_string(x = x_name, y = y_name)) +
          geom_boxplot(fill = "#f39c12", alpha = 0.7) +
          labs(title = paste("Box Plot of", y_name, "by", x_name))
      } else {
        p <- ggplot(df, aes_string(y = x_name)) +
          geom_boxplot(fill = "#f39c12", alpha = 0.7) +
          labs(title = paste("Box Plot of", x_name))
      }
      
    } else if (input$plot_type == "Dot Plot") {
      if (y_name != "None" && y_name != "") {
        p <- ggplot(df, aes_string(x = x_name, y = y_name)) +
          geom_point(color = "#16a085", size = 3, alpha = 0.7) +
          labs(title = paste("Dot Plot of", y_name, "vs", x_name))
      } else {
        p <- p + geom_dotplot(fill = "#16a085", binaxis = "x", stackdir = "center") +
          labs(title = paste("Dot Plot of", x_name))
      }
    }
    p
  })
  
  # --- Module 4 Outputs ---
  output$hyp_output_table <- renderDT({
    req(input$hyp_var1)
    df <- data_input()
    v1 <- df[[input$hyp_var1]]
    
    if (input$sample_type == "One-Sample") {
      res <- t.test(v1, mu = input$mu_val)
      res_df <- data.frame(
        Test_Type = "One-Sample T-Test",
        Variable = input$hyp_var1,
        Test_Statistic = round(as.numeric(res$statistic), 4),
        Degrees_of_Freedom = round(as.numeric(res$parameter), 2),
        P_Value = format.pval(res$p.value, digits = 4),
        Confidence_Interval_95 = paste0("[", round(res$conf.int[1], 4), ", ", round(res$conf.int[2], 4), "]")
      )
    } else {
      req(input$hyp_var2)
      v2 <- df[[input$hyp_var2]]
      res <- t.test(v1, v2)
      res_df <- data.frame(
        Test_Type = "Two-Sample T-Test",
        Variables = paste(input$hyp_var1, "vs", input$hyp_var2),
        Test_Statistic = round(as.numeric(res$statistic), 4),
        Degrees_of_Freedom = round(as.numeric(res$parameter), 2),
        P_Value = format.pval(res$p.value, digits = 4),
        Confidence_Interval_95 = paste0("[", round(res$conf.int[1], 4), ", ", round(res$conf.int[2], 4), "]")
      )
    }
    datatable(res_df, options = list(dom = 't'), rownames = FALSE)
  })
  
  # --- Module 5 Outputs ---
  reg_fit <- reactive({
    req(input$reg_x, input$reg_y)
    df <- data_input()
    lm(as.formula(paste(input$reg_y, "~", input$reg_x)), data = df)
  })
  
  output$corr_table <- renderDT({
    req(input$reg_x, input$reg_y)
    df <- data_input()
    val <- cor(df[[input$reg_x]], df[[input$reg_y]], method = input$corr_method, use = "complete.obs")
    corr_df <- data.frame(
      Variable_X = input$reg_x,
      Variable_Y = input$reg_y,
      Method = toupper(input$corr_method),
      Correlation_Coefficient = round(val, 4)
    )
    datatable(corr_df, options = list(dom = 't'), rownames = FALSE)
  })
  
  output$reg_equation <- renderUI({
    fit <- reg_fit()
    b0 <- round(coef(fit)[1], 4)
    b1 <- round(coef(fit)[2], 4)
    sign_str <- ifelse(b1 >= 0, "+", "-")
    HTML(paste0("<h4><b>Equation:</b> <i>", input$reg_y, " = ", b0, " ", sign_str, " ", abs(b1), " (", input$reg_x, ")</i></h4>"))
  })
  
  output$reg_summary_table <- renderDT({
    fit <- reg_fit()
    coef_df <- as.data.frame(summary(fit)$coefficients)
    colnames(coef_df) <- c("Estimate", "Std. Error", "t value", "p-value")
    coef_df$Parameter <- rownames(coef_df)
    coef_df <- coef_df[, c("Parameter", "Estimate", "Std. Error", "t value", "p-value")]
    coef_df$Estimate <- round(coef_df$Estimate, 4)
    coef_df$`Std. Error` <- round(coef_df$`Std. Error`, 4)
    coef_df$`t value` <- round(coef_df$`t value`, 4)
    coef_df$`p-value` <- format.pval(coef_df$`p-value`, digits = 4)
    
    datatable(coef_df, options = list(dom = 't'), rownames = FALSE)
  })
  
  output$residual_plots <- renderPlot({
    par(mfrow = c(1, 2))
    plot(reg_fit(), which = 1:2)
  })
}

# ==========================================
# 3. RUN APPLICATION
# ==========================================
shinyApp(ui = ui, server = server)
EmployeeID,Name,Department,Experience_Years,Education_Level,Age,Gender,City,Monthly_Salary
1,Employee_1,Marketing,15,Master,53,Female,Delhi,111416
2,Employee_2,Operations,7,Bachelor,25,Female,Bangalore,95271
3,Employee_3,IT,12,High School,51,Female,Hyderabad,69064
4,Employee_4,Operations,8,PhD,44,Male,Delhi,95091
5,Employee_5,Operations,15,Master,36,Female,Delhi,132450
6,Employee_6,Finance,3,High School,50,Male,Mumbai,65818
7,Employee_7,IT,14,PhD,57,Male,Mumbai,70525
8,Employee_8,IT,17,PhD,34,Female,Bangalore,44830
9,Employee_9,IT,4,Bachelor,53,Male,Hyderabad,42429
10,Employee_10,Operations,18,High School,28,Male,Mumbai,31893
11,Employee_11,Marketing,8,PhD,43,Male,Delhi,141381
12,Employee_12,IT,4,Master,49,Female,Hyderabad,104909
13,Employee_13,Operations,2,Master,23,Female,Hyderabad,72333
14,Employee_14,Finance,6,Bachelor,27,Male,Delhi,28436
15,Employee_15,Marketing,10,PhD,49,Female,Mumbai,99290
16,Employee_16,Finance,4,High School,49,Female,Delhi,101213
17,Employee_17,Marketing,18,Master,41,Female,Hyderabad,30895
18,Employee_18,Operations,12,PhD,51,Female,Chennai,44738
19,Employee_19,HR,2,PhD,32,Male,Chennai,55746
20,Employee_20,Marketing,10,Bachelor,49,Male,Bangalore,74377
21,Employee_21,Finance,4,Master,46,Female,Delhi,73404
22,Employee_22,Operations,14,Master,54,Female,Delhi,79045
23,Employee_23,Marketing,16,High School,22,Male,Bangalore,122888
24,Employee_24,HR,15,Master,48,Male,Bangalore,64790
25,Employee_25,HR,8,High School,34,Female,Bangalore,132455
26,Employee_26,IT,14,Master,24,Male,Hyderabad,30600
27,Employee_27,IT,8,Bachelor,27,Female,Delhi,119660
28,Employee_28,Finance,16,Master,29,Female,Hyderabad,118179
29,Employee_29,Marketing,13,High School,48,Male,Bangalore,65764
30,Employee_30,Marketing,18,High School,30,Male,Delhi,99543
31,Employee_31,IT,15,Bachelor,54,Female,Hyderabad,70714
32,Employee_32,Marketing,13,Master,45,Female,Hyderabad,81835
33,Employee_33,Marketing,9,Master,36,Male,Bangalore,127946
34,Employee_34,HR,15,Bachelor,53,Female,Delhi,134616
35,Employee_35,IT,13,Master,53,Male,Bangalore,130983
36,Employee_36,Operations,1,Master,45,Female,Delhi,98744
37,Employee_37,IT,7,High School,33,Male,Chennai,81491
38,Employee_38,Operations,9,Master,23,Male,Mumbai,149123
39,Employee_39,HR,1,Master,24,Male,Mumbai,43589
40,Employee_40,Finance,12,Bachelor,38,Female,Mumbai,68484
41,Employee_41,Marketing,8,Bachelor,23,Female,Bangalore,107989
42,Employee_42,HR,11,PhD,23,Male,Chennai,61212
43,Employee_43,Marketing,19,High School,49,Female,Delhi,68525
44,Employee_44,Finance,17,Master,44,Male,Hyderabad,72202
45,Employee_45,Finance,8,Master,53,Male,Delhi,57635
46,Employee_46,HR,3,PhD,54,Female,Hyderabad,88208
47,Employee_47,Finance,3,Master,22,Female,Delhi,58828
48,Employee_48,Operations,1,High School,40,Male,Chennai,43711
49,Employee_49,Finance,5,PhD,23,Female,Hyderabad,28420
50,Employee_50,Marketing,10,High School,47,Female,Bangalore,121752

---
title: "User Guide"
author: "BUTTERCREAME LATTE"
date: "`r Sys.Date()`"
output: pdf_document
---

```{r setup, include=FALSE}
knitr::opts_chunk$set(echo = TRUE)
```

## R Markdown
# Application Operating Manual
# Welcome to the Statistical Analysis Dashboard! Follow these instructions to operate the app:

# Data Input: Upload a CSV or XLSX file to unlock all analytical modules.
# Descriptive Stats: Choose variables to inspect central tendency, dispersion, or frequency counts.
# Visualization: Generate interactive plots (Histogram, Density, Bar, Pie, Line, Box Plot, Dot Plot) with dynamic settings.
# Hypothesis Tests: Run automated inferential tests by toggling between sample paradigms and test specifications.
# Regression: Fit simple linear regression models to view coefficients, mathematical equations, and residual diagnostic plots.
