library(shiny)
library(tidyverse)
library(scales)

# Get data using load_life_tables()
source("data_prep.R") 

# Ensure cache exists
# Run prepare_cache() once beforehand if needed
life_tbl <- load_life_tables()

interpolate_ex <- function(tbl, age, sex) {
  df <- tbl %>% filter(sex == !!sex) %>% arrange(age)
  approx(x = df$age, y = df$ex, xout = age, rule = 2)$y
}

ui <- fluidPage(
  titlePanel("Time for a mid-life crisis?"),
  sidebarLayout(
    sidebarPanel(
      numericInput("age", "Your age (years):", value = 21, min = 0, max = 110, step = 0.1),
      radioButtons("sex", "Sex:", choices = c("Male","Female"), inline = TRUE),
      helpText("Data: ONS National life tables (UK, 2021–2023)")
    ),
    mainPanel(
      h4("Results"),
      verbatimTextOutput("summary"),
      plotOutput("plot", height = 360),
      tags$hr(style="margin-top: 30px;"),
      tags$div(
        style = "font-size: 0.85em; color: #555; margin-top: 10px;",
        strong("Disclaimer:"),
        "This tool uses UK ",
        strong("period"),
        " life expectancy, assuming that current age-specific mortality rates",
        " remain constant throughout the rest of life. It does not reflect future improvements",
        " in mortality, nor account for personal risk factors such as medical history,",
        " genetics, or socioeconomic determinants of health. Individual life expectancy",
        " may differ substantially from these statistical estimates."
      )
    )
  )
)

server <- function(input, output, session) {
  calc <- reactive({
    a <- input$age; s <- input$sex
    ex  <- interpolate_ex(life_tbl, a, s)
    exp_age <- a + ex
    mid_age <- 0.5 * exp_age
    list(age = a, sex = s, ex = ex, expected_age = exp_age, mid_age = mid_age)
  })
  
  output$summary <- renderPrint({
    c <- calc()
    
    mid_window <- 2 
    
    before_after <- if (abs(c$age - c$mid_age) <= mid_window) {
      "You are approximately at your mid-life point."
    } else if (c$age < c$mid_age) {
      paste0("You haven’t reached your mid-life point yet — about ",
             round(c$mid_age - c$age, 1), " years to go.")
    } else {
      paste0("You have passed your mid-life point by around ",
             round(c$age - c$mid_age, 1), " years.")
    }
    
    cat(
      sprintf("Sex: %s\nAge: %.1f years\n", c$sex, c$age),
      sprintf("Remaining life expectancy (period): %.2f years\n", c$ex),
      sprintf("Expected age at death: %.2f years\n", c$expected_age),
      sprintf("Your ‘mid-life’ age: %.2f years\n", c$mid_age),
      sprintf("\n%s\n", before_after)
    )
  })
  
  output$plot <- renderPlot({
    df <- life_tbl %>% filter(sex == input$sex) %>% arrange(age)
    c  <- calc()
    
    ggplot(df, aes(age, ex)) +
      geom_line() +
      geom_point(aes(x = c$age, y = c$ex), size = 3) +
      geom_vline(xintercept = c$mid_age, linetype = 2) +
      annotate("text", x = c$age, y = c$ex, label = "You", vjust = -1) +
      annotate("text", x = c$mid_age, y = max(df$ex, na.rm = TRUE)*0.15,
               label = paste0("Mid-life ≈ ", round(c$mid_age, 1), "y"),
               angle = 90, vjust = -0.5) +
      scale_x_continuous("Age (years)", breaks = pretty_breaks()) +
      ylab("Remaining life expectancy (years)") +
      theme_bw(base_size = 12)
  })
}

shinyApp(ui, server)