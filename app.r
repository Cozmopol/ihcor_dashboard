# Load packages ---
library(shiny)
library(bslib)
library(flowchart)
library(tidyverse)
library(readr)

# Load data ---
ihcor_data <- read_csv("data/IHCoRWP3_DATA_2025-08-14_1957.csv")

# Define the UI for the application
# The side panel should containg groups of 3 levels
# Level 1: All or per site
# Level 2: Per age group
# Level 3: Per chp group
# The main panel contains a flowchart of the data
# Ideally, I would want to have a flowchart which
# gives a basic summary when hovering over the nodes
ui <- fluidPage(
  theme = bs_theme(version = 4, bootswatch = "flatly"),
  titlePanel("IHCoR Dashboard"),
  sidebarLayout(
    sidebarPanel(
      h3("Filter Options"),
      selectInput("site", "Select Site:", choices = c("All", "Chasimba", "Matsangoni", "Side by Side Comparison")),
      selectInput("age_group", "Select Age Group:", choices = c("All", "Age Groups")),
      selectInput("chp_group", "Select CHP Group:", choices = c("All", "CHP Groups"))
    ),
    mainPanel(
      h3("Data Flowchart"),
      plotOutput("flowchart", height = "600px"),
      p("Hover over the nodes for more information.")
    )
  )
)

# Define server logic required to draw the flowchart
server <- function(input, output) {
# Reactive expression to filter data based on inputs
filtered_data <- reactive({
  data <- ihcor_data

  # Apply site filter
  if (input$site == "Chasimba") {
    data <- data |>
      filter(str_detect(redcap_data_access_group, "chasimba"))
  } else if (input$site == "Matsangoni") {
    data <- data |>
      filter(str_detect(redcap_data_access_group, "matsangoni"))
  }

    return(data)
  })
  output$flowchart <- renderPlot({
    data <- filtered_data()

    ## Start the flowchart generation
    data_fc <- data |>
      as_fc()

    data |>
      group_by(record_id) |>
      summarise(
        across(
        everything(),
        ~ reduce(., coalesce),
        .names = "{col}"
        ),
        .groups = "drop"
      ) |>
      mutate(eligible = as.factor(eligible)) |>
      as_fc(label = "Patients approached") |>
      # Eligibility filter
      fc_filter(eligible == 1, label = "Eligible participants",
                show_exc = TRUE, label_exc = "Inelligible") |>
      # Filter by consent
      fc_filter(consent == 1, label = "Consented participants",
                show_exc = TRUE, label_exc = "Non consent") |>
      fc_filter(ke_refer_clinic == 1, label = "Referred to Clinic",
                show_exc = TRUE, label_exc = "Not referred") |>
      fc_filter(ke_referred_visited == 1, label = "Visited the clinic",
                show_exc = TRUE, label_exc = "Did not visit the clinic") |>
      fc_split(eligible_single_pill,
               label = c("Put on lifestyle advice only",
                         "Started on single pill combination"),
               na.rm = TRUE) |>
      fc_draw()
  })
}

shinyApp(ui = ui, server = server)
