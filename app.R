# WealthBridge Shiny App
# Benedette Ebbi
# 11/28/2026

install.packages("DT")
library(shiny)
library(bslib)
library(tidyverse)
library(plotly)
library(scales)
library(DT)

# Define UI
ui <- page_sidebar(
  title = "WealthBridge: Retirement Financial Forecasting Model",
  theme = bs_theme(version = 5, bootswatch = "flatly"),
  
  sidebar = sidebar(
    title = "Simulation Inputs",
    width = 330,
    
    # Section 1: Current Financial State
    h5("1. Current Financial State"),
    numericInput("current_age", "Current Age", value = 30, min = 18, max = 100),
    numericInput("current_balance", "Current Portfolio Balance ($)", value = 50000, min = 0, step = 1000),
    numericInput("annual_income", "Annual Income ($)", value = 80000, min = 0, step = 1000),
    numericInput("monthly_contribution", "Monthly Savings Contribution ($)", value = 1000, min = 0, step = 50),
    
    hr(),
    
    # Section 2: Future Retirement Goals
    h5("2. Future Retirement Goals"),
    sliderInput("retirement_age", "Target Retirement Age", value = 65, min = 40, max = 80, step = 1),
    sliderInput("desired_income", "Desired Annual Retirement Income ($)", value = 60000, min = 10000, max = 250000, step = 5000),
    sliderInput("expected_return", "Expected Rate of Return (%)", value = 7.0, min = 1.0, max = 12.0, step = 0.5),
    sliderInput("inflation_rate", "Inflation Rate (%)", value = 2.5, min = 0.0, max = 6.0, step = 0.1)
  ),
  
  # Main Dashboard KPI Cards
  layout_columns(
    col_widths = c(4, 4, 4),
    
    value_box(
      title = "Projected Balance at Retirement",
      value = textOutput("balance_at_retire"),
      showcase = icon("piggy-bank"),
      theme = "success"
    ),
    value_box(
      title = "Savings Rate (% of Income)",
      value = textOutput("effective_savings_rate"),
      showcase = icon("percent"),
      theme = "info"
    ),
    uiOutput("sustainability_box")
  ),
  
  # Tabbed Output Panels
  navset_card_underline(
    nav_panel(
      title = "Forecast Chart",
      plotlyOutput("forecast_plot", height = "400px")
    ),
    nav_panel(
      title = "Descriptive Summary",
      tableOutput("summary_stats")
    ),
    nav_panel(
      title = "Detailed Data Table",
      DT::dataTableOutput("projection_table")
    )
  )
)

# Define Server Logic
server <- function(input, output, session) {
  
  # Reactive projection data frame
  projection_data <- reactive({
    req(input$current_age, input$retirement_age)
    
    # Validation to prevent invalid age ranges
    if (input$current_age >= input$retirement_age) {
      return(data.frame())
    }
    
    # Timeline setup (Current Age to Age 95)
    start_age <- input$current_age
    end_age <- 95
    timeline <- start_age:end_age
    n <- length(timeline)
    
    # Pre-allocate vectors
    age_vec <- timeline
    balance_vec <- numeric(n)
    contribution_vec <- numeric(n)
    withdrawal_vec <- numeric(n)
    growth_vec <- numeric(n)
    
    # Convert monthly contribution to annual contribution
    annual_contribution <- input$monthly_contribution * 12
    
    # Real rate of return (adjusted for inflation)
    real_return_rate <- (1 + (input$expected_return / 100)) / (1 + (input$inflation_rate / 100)) - 1
    
    # Year-by-year simulation loop
    for (i in 1:n) {
      sim_age <- age_vec[i]
      
      if (i == 1) {
        # Starting year baseline
        balance_vec[i] <- input$current_balance
        contribution_vec[i] <- annual_contribution
        withdrawal_vec[i] <- 0
        growth_vec[i] <- (balance_vec[i] + annual_contribution) * real_return_rate
        balance_vec[i] <- balance_vec[i] + annual_contribution + growth_vec[i]
      } else {
        prev_balance <- balance_vec[i - 1]
        
        if (sim_age <= input$retirement_age) {
          # Pre-Retirement Accumulation Phase
          contribution_vec[i] <- annual_contribution
          withdrawal_vec[i] <- 0
          growth_vec[i] <- (prev_balance + annual_contribution) * real_return_rate
          balance_vec[i] <- prev_balance + annual_contribution + growth_vec[i]
        } else {
          # Post-Retirement Drawdown Phase
          contribution_vec[i] <- 0
          withdrawal_vec[i] <- input$desired_income
          
          if (prev_balance > 0) {
            growth_vec[i] <- max(0, prev_balance - input$desired_income) * real_return_rate
            balance_vec[i] <- max(0, prev_balance - input$desired_income + growth_vec[i])
          } else {
            growth_vec[i] <- 0
            balance_vec[i] <- 0
          }
        }
      }
    }
    
    tibble(
      Age = age_vec,
      Phase = if_else(Age <= input$retirement_age, "Current to Retirement", "Retirement Drawdown"),
      Annual_Contribution = contribution_vec,
      Retirement_Income_Draw = withdrawal_vec,
      Investment_Growth = growth_vec,
      Ending_Balance = balance_vec
    )
  })
  
  # KPI 1: Balance at Target Retirement Age
  output$balance_at_retire <- renderText({
    df <- projection_data()
    if (nrow(df) == 0) return("$0")
    
    retire_val <- df %>%
      filter(Age == input$retirement_age) %>%
      pull(Ending_Balance)
    
    dollar(retire_val, accuracy = 1)
  })
  
  # KPI 2: Effective Annual Savings Rate (links Monthly Contribution to Annual Income)
  output$effective_savings_rate <- renderText({
    req(input$annual_income)
    if (input$annual_income <= 0) return("N/A")
    
    annual_contrib <- input$monthly_contribution * 12
    rate <- (annual_contrib / input$annual_income) * 100
    paste0(round(rate, 1), "% (", dollar(annual_contrib, accuracy = 1), "/yr)")
  })
  
  # KPI 3: Dynamic Sustainability Status Box
  output$sustainability_box <- renderUI({
    df <- projection_data()
    if (nrow(df) == 0) {
      return(value_box(
        title = "Goal Sustainability",
        value = "Invalid Age Range",
        showcase = icon("triangle-exclamation"),
        theme = "danger"
      ))
    }
    
    final_balance <- df %>% filter(Age == 95) %>% pull(Ending_Balance)
    status_text <- if (final_balance > 0) "On Track (Past Age 95)" else "Shortfall Before Age 95"
    box_theme <- if (final_balance > 0) "primary" else "danger"
    
    value_box(
      title = "Goal Sustainability",
      value = status_text,
      showcase = icon("shield-halved"),
      theme = box_theme
    )
  })
  
  # Descriptive Summary Table
  output$summary_stats <- renderTable({
    df <- projection_data()
    if (nrow(df) == 0) return(NULL)
    
    years_to_goal <- input$retirement_age - input$current_age
    peak_balance <- max(df$Ending_Balance)
    peak_age <- df$Age[which.max(df$Ending_Balance)]
    total_contributions <- sum(df$Annual_Contribution)
    total_growth <- sum(df$Investment_Growth)
    
    depletion_age <- df %>%
      filter(Phase == "Retirement Drawdown", Ending_Balance == 0) %>%
      slice(1) %>%
      pull(Age)
    
    depletion_status <- if (length(depletion_age) == 0) "Never (Sustains past age 95)" else paste("Age", depletion_age)
    
    tibble(
      `Forecast Metric` = c(
        "Years Until Target Retirement",
        "Peak Portfolio Balance",
        "Age at Peak Balance",
        "Total Out-of-Pocket Contributions",
        "Total Real Investment Growth",
        "Projected Portfolio Depletion"
      ),
      `Value` = c(
        paste(years_to_goal, "years"),
        dollar(peak_balance, accuracy = 1),
        paste("Age", peak_age),
        dollar(total_contributions, accuracy = 1),
        dollar(total_growth, accuracy = 1),
        depletion_status
      )
    )
  }, colnames = TRUE, striped = TRUE, spacing = "m")
  
  # Interactive Plotly Chart
  output$forecast_plot <- renderPlotly({
    df <- projection_data()
    if (nrow(df) == 0) return(NULL)
    
    p <- ggplot(df, aes(
      x = Age,
      y = Ending_Balance,
      fill = Phase,
      text = paste(
        "Age:", Age,
        "<br>Portfolio Balance:", dollar(Ending_Balance, accuracy = 1),
        "<br>Phase:", Phase
      )
    )) +
      geom_col(alpha = 0.85) +
      geom_vline(xintercept = input$retirement_age, linetype = "dashed", color = "#e74c3c", linewidth = 0.8) +
      scale_y_continuous(labels = dollar_format()) +
      scale_fill_manual(values = c("Current to Retirement" = "#2c3e50", "Retirement Drawdown" = "#18bc9c")) +
      labs(
        x = "Age",
        y = "Projected Balance (Today's Dollars)",
        fill = "Forecast Phase"
      ) +
      theme_minimal() +
      theme(legend.position = "bottom")
    
    ggplotly(p, tooltip = "text")
  })
  
  # Detailed Year-by-Year Data Table
  output$projection_table <- DT::renderDataTable({
    df <- projection_data()
    if (nrow(df) == 0) return(NULL)
    
    df %>%
      mutate(
        Annual_Contribution = dollar(Annual_Contribution, accuracy = 1),
        Retirement_Income_Draw = dollar(Retirement_Income_Draw, accuracy = 1),
        Investment_Growth = dollar(Investment_Growth, accuracy = 1),
        Ending_Balance = dollar(Ending_Balance, accuracy = 1)
      ) %>%
      DT::datatable(options = list(pageLength = 10), rownames = FALSE)
  })
}

# Run the application
shinyApp(ui = ui, server = server)