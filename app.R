library(shiny)
library(shinydashboard)
library(tidyverse)
library(plotly)
library(DT)
library(caret)
library(randomForest)
library(ggcorrplot)
library(shinycssloaders)
library(thematic)

thematic_shiny()

options(shiny.launch.browser = TRUE)

df <- read.csv("glassdoor_jobs.csv", stringsAsFactors = FALSE)

clean_salary <- function(x) {
  x <- gsub("\\$", "", x)
  x <- gsub("K", "", x, fixed = TRUE)
  x <- gsub("Employer Provided Salary:", "", x, fixed = TRUE)
  x <- gsub("Per Hour", "", x, fixed = TRUE)
  x <- gsub("\\(Glassdoor est\\.\\)", "", x)
  trimws(x)
}

salary_clean <- clean_salary(df$Salary.Estimate)
salary_split <- strsplit(salary_clean, "-")

get_num <- function(x, pos) {
  out <- sapply(x, function(z) if (length(z) >= pos) z[pos] else NA_character_)
  suppressWarnings(as.numeric(trimws(out)))
}

df$MinSalary <- get_num(salary_split, 1)
df$MaxSalary <- get_num(salary_split, 2)
df$AvgSalary <- rowMeans(cbind(df$MinSalary, df$MaxSalary), na.rm = TRUE)
df$AvgSalary[is.nan(df$AvgSalary)] <- NA
df <- df %>% filter(!is.na(AvgSalary))

df$Company.Name <- gsub("\\n.*", "", df$Company.Name)

df$State <- sapply(strsplit(df$Location, ","), function(x) {
  if (length(x) > 1) trimws(x[2]) else "Unknown"
})

df$Python <- ifelse(grepl("python", tolower(df$Job.Description)), 1, 0)
df$R <- ifelse(grepl("\\br\\b", tolower(df$Job.Description)), 1, 0)
df$SQL <- ifelse(grepl("sql", tolower(df$Job.Description)), 1, 0)
df$Spark <- ifelse(grepl("spark", tolower(df$Job.Description)), 1, 0)
df$AWS <- ifelse(grepl("aws", tolower(df$Job.Description)), 1, 0)

# =========================
# MODEL PREPARATION
# =========================
model_df <- df %>%
  select(
    AvgSalary,
    Rating,
    Python,
    SQL,
    Spark,
    AWS
  ) %>%
  na.omit()

set.seed(123)
idx <- createDataPartition(model_df$AvgSalary, p = 0.8, list = FALSE)
train_data <- model_df[idx, ]
test_data <- model_df[-idx, ]

rf_model <- randomForest(
  AvgSalary ~ .,
  data = train_data,
  ntree = 300,
  importance = TRUE,
  na.action = na.omit
)

predictions <- predict(rf_model, test_data)
rmse <- sqrt(mean((predictions - test_data$AvgSalary)^2, na.rm = TRUE))

ui <- dashboardPage(
  skin = "purple",
  dashboardHeader(title = "Salary Intelligence Dashboard"),
  dashboardSidebar(
    width = 260,
    sidebarMenu(
      menuItem("Dashboard", tabName = "dashboard", icon = icon("chart-line")),
      menuItem("Analytics", tabName = "analytics", icon = icon("chart-bar")),
      menuItem("Prediction", tabName = "prediction", icon = icon("wand-magic-sparkles")),
      menuItem("Dataset", tabName = "dataset", icon = icon("table")),
      menuItem("About", tabName = "about", icon = icon("circle-info"))
    )
  ),
  dashboardBody(
    tags$head(
      tags$style(HTML("
        .content-wrapper, .right-side {
          background: linear-gradient(180deg, #0b1020 0%, #111827 100%);
          color: #f9fafb;
        }
        .box {
          border-radius: 18px;
          border: 1px solid rgba(255,255,255,0.08);
          background: rgba(17,24,39,0.95);
          color: #f9fafb;
          box-shadow: 0 10px 30px rgba(0,0,0,0.18);
        }
        .small-box {
          border-radius: 18px;
        }
        .skin-purple .main-header .logo {
          background: #6d28d9;
          font-weight: 700;
        }
        .skin-purple .main-header .navbar {
          background: #7c3aed;
        }
        .skin-purple .main-sidebar {
          background: #0f172a;
        }
        .box-title {
          font-weight: 700;
        }
        .content {
          padding-top: 20px;
        }
      "))
    ),
    tabItems(
      tabItem(
        tabName = "dashboard",
        fluidRow(
          valueBoxOutput("jobsBox", width = 4),
          valueBoxOutput("salaryBox", width = 4),
          valueBoxOutput("ratingBox", width = 4)
        ),
        fluidRow(
          box(
            width = 6, title = "Top Industries by Salary", status = "primary",
            solidHeader = TRUE, height = 420,
            withSpinner(plotlyOutput("industryPlot", height = 330))
          ),
          box(
            width = 6, title = "Salary Distribution", status = "warning",
            solidHeader = TRUE, height = 420,
            plotlyOutput("salaryDistribution", height = 330)
          )
        ),
        fluidRow(
          box(
            width = 12, title = "Top Job Listings", status = "success",
            solidHeader = TRUE,
            DTOutput("jobTable")
          )
        )
      ),
      tabItem(
        tabName = "analytics",
        fluidRow(
          box(width = 6, title = "Average Salary by State", status = "primary",
              solidHeader = TRUE, height = 420, plotlyOutput("statePlot", height = 330)),
          box(width = 6, title = "Ratings vs Salary", status = "danger",
              solidHeader = TRUE, height = 420, plotlyOutput("ratingSalaryPlot", height = 330))
        ),
        fluidRow(
          box(width = 12, title = "Skills Correlation Heatmap", status = "info",
              solidHeader = TRUE, plotOutput("correlationPlot", height = 500))
        ),
        fluidRow(
          box(width = 12, title = "Random Forest Feature Importance", status = "success",
              solidHeader = TRUE, plotOutput("importancePlot", height = 400))
        )
      ),
      tabItem(
        tabName = "prediction",
        fluidRow(
          box(
            width = 4, title = "Inputs", status = "primary", solidHeader = TRUE,
            sliderInput("rating", "Company Rating", min = 1, max = 5, value = 3.5, step = 0.1),
            selectInput("size", "Company Size", choices = sort(unique(as.character(na.omit(train_data$Size))))),
            selectInput("industry", "Industry", choices = sort(unique(as.character(na.omit(train_data$Industry))))),
            selectInput("sector", "Sector", choices = sort(unique(as.character(na.omit(train_data$Sector))))),
            checkboxInput("python", "Python Skill", TRUE),
            checkboxInput("sql", "SQL Skill", TRUE),
            checkboxInput("spark", "Spark Skill", FALSE),
            checkboxInput("aws", "AWS Skill", FALSE),
            actionButton("predictBtn", "Predict Salary", icon = icon("wand-magic-sparkles"), class = "btn btn-success")
          ),
          box(
            width = 8, title = "Prediction Result", status = "success", solidHeader = TRUE,
            h2(textOutput("predictionText"), align = "center"),
            plotlyOutput("predictionGauge", height = 320),
            h4("Interpretation"),
            verbatimTextOutput("predictionInterpretation")
          )
        )
      ),
      tabItem(
        tabName = "dataset",
        fluidRow(
          box(
            width = 12, title = "Dataset Preview", status = "primary", solidHeader = TRUE,
            h3("Glassdoor Jobs Dataset"),
            p("Interactive preview of the cleaned dataset used for analytics and prediction."),
            DTOutput("datasetPreview")
          )
        )
      ),
      tabItem(
        tabName = "about",
        fluidRow(
          box(
            width = 12, title = "About", status = "warning", solidHeader = TRUE,
            h2("Salary Intelligence Dashboard"),
            p("This app analyzes salary data from Glassdoor and predicts salary using a Random Forest regression model."),
            h3("Model performance"),
            h4(textOutput("rmseText")),
            h3("Features"),
            tags$ul(
              tags$li("Salary analytics by industry, state, and rating"),
              tags$li("Interactive job table and plots"),
              tags$li("Salary prediction using company attributes and skill signals")
            )
          )
        )
      )
    )
  )
)

server <- function(input, output, session) {

  output$jobsBox <- renderValueBox({
    valueBox(nrow(df), "Total Job Listings", icon("briefcase"), color = "purple")
  })

  output$salaryBox <- renderValueBox({
    valueBox(paste0("$", round(mean(df$AvgSalary, na.rm = TRUE), 2), "K"), "Average Salary", icon("dollar-sign"), color = "green")
  })

  output$ratingBox <- renderValueBox({
    valueBox(round(mean(df$Rating, na.rm = TRUE), 2), "Average Company Rating", icon("star"), color = "yellow")
  })

  output$industryPlot <- renderPlotly({
    industry_salary <- df %>%
      group_by(Industry) %>%
      summarise(AvgSalary = mean(AvgSalary, na.rm = TRUE), .groups = "drop") %>%
      drop_na() %>%
      arrange(desc(AvgSalary)) %>%
      slice_head(n = 10)

    p <- ggplot(industry_salary, aes(x = reorder(Industry, AvgSalary), y = AvgSalary, fill = AvgSalary)) +
      geom_col(show.legend = FALSE) +
      coord_flip() +
      theme_minimal(base_size = 13) +
      labs(x = NULL, y = "Average Salary")
    ggplotly(p)
  })

  output$salaryDistribution <- renderPlotly({
    p <- ggplot(df, aes(x = AvgSalary)) +
      geom_histogram(bins = 30, fill = "#8b5cf6", color = "white", alpha = 0.95) +
      theme_minimal(base_size = 13) +
      labs(x = "Average Salary (K)", y = "Count")
    ggplotly(p)
  })

  output$jobTable <- renderDT({
    datatable(
      df[, c("Job.Title", "Company.Name", "Industry", "AvgSalary", "Rating")],
      options = list(pageLength = 10, scrollX = TRUE),
      filter = "top"
    )
  })

  output$statePlot <- renderPlotly({
    state_salary <- df %>%
      filter(State != "Unknown") %>%
      group_by(State) %>%
      summarise(AvgSalary = mean(AvgSalary, na.rm = TRUE), .groups = "drop") %>%
      arrange(desc(AvgSalary)) %>%
      slice_head(n = 15)

    p <- ggplot(state_salary, aes(x = reorder(State, AvgSalary), y = AvgSalary, fill = AvgSalary)) +
      geom_col(show.legend = FALSE) +
      coord_flip() +
      theme_minimal(base_size = 13) +
      labs(x = NULL, y = "Average Salary")
    ggplotly(p)
  })

  output$ratingSalaryPlot <- renderPlotly({
    p <- ggplot(df, aes(x = Rating, y = AvgSalary)) +
      geom_point(alpha = 0.6, color = "#22c55e", size = 2.5) +
      theme_minimal(base_size = 13) +
      labs(x = "Company Rating", y = "Average Salary")
    ggplotly(p)
  })

  output$correlationPlot <- renderPlot({
    corr_data <- df %>% select(Python, SQL, Spark, AWS, AvgSalary)
    corr_matrix <- cor(corr_data, use = "complete.obs")
    ggcorrplot(corr_matrix, lab = TRUE, type = "lower", colors = c("#8b5cf6", "white", "#22c55e"))
  })

  output$importancePlot <- renderPlot({
    varImpPlot(rf_model, main = "Feature Importance")
  })

  prediction_result <- eventReactive(input$predictBtn, {
    new_data <- data.frame(
      Rating = input$rating,
      Size = factor(input$size, levels = levels(train_data$Size)),
      Type.of.ownership = factor("Company - Private", levels = levels(train_data$Type.of.ownership)),
      Industry = factor(input$industry, levels = levels(train_data$Industry)),
      Sector = factor(input$sector, levels = levels(train_data$Sector)),
      Revenue = factor("Unknown / Non-Applicable", levels = levels(train_data$Revenue)),
      Python = as.integer(input$python),
      SQL = as.integer(input$sql),
      Spark = as.integer(input$spark),
      AWS = as.integer(input$aws)
    )

    predict(rf_model, new_data)
  })

  output$predictionText <- renderText({
    req(prediction_result())
    paste0("$", round(prediction_result(), 2), "K")
  })

  output$predictionInterpretation <- renderText({
    req(prediction_result())
    paste(
      "The prediction reflects company rating, size, industry, sector, and technical skill indicators.",
      "Higher technical demand often pushes predicted salaries upward."
    )
  })

  output$predictionGauge <- renderPlotly({
    req(prediction_result())
    plot_ly(
      type = "indicator",
      mode = "gauge+number",
      value = as.numeric(prediction_result()),
      gauge = list(
        axis = list(range = list(0, max(df$AvgSalary, na.rm = TRUE))),
        bar = list(color = "#22c55e"),
        steps = list(
          list(range = c(0, quantile(df$AvgSalary, 0.33, na.rm = TRUE)), color = "#f8fafc"),
          list(range = c(quantile(df$AvgSalary, 0.33, na.rm = TRUE), quantile(df$AvgSalary, 0.66, na.rm = TRUE)), color = "#ddd6fe"),
          list(range = c(quantile(df$AvgSalary, 0.66, na.rm = TRUE), max(df$AvgSalary, na.rm = TRUE)), color = "#c4b5fd")
        )
      )
    )
  })

  output$datasetPreview <- renderDT({
    datatable(head(df, 20), options = list(pageLength = 10, scrollX = TRUE))
  })

  output$rmseText <- renderText({
    paste0("RMSE: ", round(rmse, 2))
  })
}

shinyApp(ui, server)