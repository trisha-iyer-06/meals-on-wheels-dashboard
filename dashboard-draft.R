# everything marked PLACEHOLDER is fake data/text that should be replaced

library(shiny)
library(bslib)
library(tidyverse)
library(janitor)
library(plotly)
library(shinythemes)
library(readxl)
library(scales)
library(DT)
library(sf)
#library(leaflet) #for if we want to make maps interactive later

# Data import -----
# Load in data that is already cleaned/wrangled with EDA code in other files 
# save these from the EDA scripts with saveRDS(), then read them in here, e.g.
# ex. numbers_df <- readRDS("data/numbers_by_month.rds")

# Define any functions you'll need to use upfront
# ex. hide any group smaller than 10 people
suppress_small <- function(n, k = 10) {
  ifelse(n < k, NA, n)
}

# a blank plotly for copy/pasting
placeholder_plot <- function(msg) {
  plotly_empty() |>
    layout(title = msg)
}

# Read in data frames here

# for real maps with sf:
# zcta_shapes <- tidycensus::get_acs(geography = "zcta", variables = "B01001_001", geometry = TRUE)
# geo_sf <- zcta_shapes |> left_join(geo_df, by = c("GEOID" = "zip"))
# save the joined/simplified sf object with saveRDS() so the app loads it instead of downloading each time

# UI -----

ui <- fluidPage(
  theme = shinytheme("cerulean"),
  navset_tab(
    
    # Tab 1: GEOGRAPHY
    nav_panel(
      "Geography",
      tags$h2("Where we serve"), # an HTML header, can change to h3 for different size etc.
      fluidRow(
        column(
          4,
          selectInput(
            "geo_layer",
            label = "Map Layer",
            choices = c("Clients" = "clients", "Waitlist" = "waitlist"),
            selected = "clients"
          )
        ),
        column(8, tags$p("PLACEHOLDER: one sentence on what this map shows."))
      ),
      fluidRow(
        column(8, plotlyOutput("geo_plot", height = "400px")),
        column(
          4,
          tags$h4("Notes"),
          tags$p("PLACEHOLDER: caveats (ZIP-level only, margins of error on population estimates, etc.)")
        )
      )
    ),
    
    # Tab 2: MOBILITY
    nav_panel(
      "Mobility",
      tags$h2("Mobility On and Off the Waitlist"),
      fluidRow(
        column(
          4,
          selectInput(
            "mob_group",
            label = "Compare by",
            choices = c("Age group", "Race", "Veteran Status", "Zipcode"),
            selected = "Age group"
          )
        ),
        column(8, tags$p("An Analysis of Experience on the Waitlist"))
      ),
      fluidRow(
        column(6, plotlyOutput("mob_time_plot", height = "300px")),
        column(6, 
          tabsetPanel(
            tabPanel("Still on waitlist",
              plotlyOutput("mob_transitions_plot", height = "300px")
              ),
            tabPanel("Left Waitlist",
                     plotlyOutput("mob_trainsitions_plot_2", height = "300px")
                  )
                )
             )
          ),
    fluidRow(
      column(12, tags$p("Individual Journeys")), 
      column(12, 
             tabsetPanel(
               tabPanel("Person 1", 
                  plotlyOutput("person_1_journey_plot", height = "300px")
                ),
               tabPanel("Person 2", 
                        plotlyOutput("person_2_journey_plot", height = "300px")
                      ),
               tabPanel("Person 3", 
                        plotlyOutput("person_3_journey_plot", height = "300px")
                    )
                  )
                )
              )
           ),
    # Tab 3: NUMBERS OF CLIENTS & DEMOGRAPHICS SERVED
    nav_panel(
      "Clients & Demographics",
      tags$h2("Who we serve"),
      fluidRow(
        column(
          12,
          tabsetPanel(
            tabPanel(
              "Numbers of Clients",
              plotlyOutput("numbers_plot", height = "300px"),
              tableOutput("numbers_table")
            ),
            tabPanel(
              "Demographics Served",
              plotlyOutput("demo_plot", height = "300px"),
              tags$div(
                style = "display: flex; justify-content: center; margin-top: 15px;",
                radioButtons(
                  "demo_pop",
                  label = NULL,
                  choices = c("Clients", "Waitlist"),
                  selected = "Clients",
                  inline = TRUE
                )
              )
            )
          )
        )
      )
    ),
    
    # Tab 4: FUNDING SOURCES
    nav_panel(
      "Funding Sources",
      tags$h2("How services are funded"),
      fluidRow(
        column(
          4,
          selectInput(
            "funding_fy",
            label = "Fiscal Year",
            choices = c("FY22", "FY23", "FY24", "FY25", "FY26"),
            selected = "FY26"
          )
        ),
        column(8, tags$p("PLACEHOLDER: one sentence on the funding mix."))
      ),
      fluidRow(
        column(6, DT::dataTableOutput("funding_table")),
        column(6, plotlyOutput("funding_plot", height = "300px"))
      )
    ),
    
    #Tab 5: FINAL RECOMMENDATIONS
    nav_panel(
      "Recommendations",
      tags$h2("Final Recommendations"),
      tags$p("PLACEHOLDER: short intro on how the recommendations connect to the findings."),
      fluidRow(
        column(
          12,
          tags$h4("Recommendation 1"),
          tags$p(tags$b("Finding: "), "PLACEHOLDER"),
          tags$p(tags$b("Evidence: "), "PLACEHOLDER (which tab/chart, and how strong the evidence is)"),
          tags$p(tags$b("Recommendation: "), "PLACEHOLDER"),
          tags$hr(),
          tags$h4("Recommendation 2"),
          tags$p(tags$b("Finding: "), "PLACEHOLDER"),
          tags$p(tags$b("Evidence: "), "PLACEHOLDER"),
          tags$p(tags$b("Recommendation: "), "PLACEHOLDER"),
          tags$hr(),
          tags$h4("Suggested data to collect in the future"),
          tags$ul(
            tags$li("PLACEHOLDER"),
            tags$li("PLACEHOLDER")
          )
        )
      )
    ),
    
    #Tab 6: ABOUT
    nav_panel(
      "About/References",
      tags$h2("About the Creators and References"),
      fluidRow(
        # example of using html files for write-ups
        # column(
        #   12,
        #   tabsetPanel(
        #     tabPanel("About", htmlFrame("about.html")),
        #     tabPanel("References", htmlFrame("data/README.html"))
        #   )
        # )
      )
    )
  )
)

# Server------

server <- function(input, output, session) {
  
  # Access a data frame interactively
  # helpful for filtering/sorting by a user selection e.g. waitlist/client radio buttons
  # call it like a function, like demo_filtered(), everywhere you use it
  demo_filtered <- reactive({
    demo_df |> filter(group_type == input$demo_pop) #why we need the reactive element
  })
  
  funding_filtered <- reactive({
    funding_df |>
      filter(fy == input$funding_fy) |>
      select(`Funding Group` = funding_group, `People` = n)
  })
  
  ## Geography----------------
  
  #Make a map (placeholder until the sf object is ready)
  ##swap in geo_sf and geom_sf() once the ZIP shapes are joined; input$geo_layer picks which data to show
  output$geo_plot <- renderPlotly({
    placeholder_plot("PLACEHOLDER: map of clients per 1,000 adults 60+ by ZIP")
  })
  
  ##Mobility----------------
  
  output$mob_time_plot <- renderPlotly({
    placeholder_plot("Average Time Spent on Waitlist")
  })
  
  output$mob_transitions_plot <- renderPlotly({
    placeholder_plot("People Still Waiting")
  })
  
  output$mob_trainsitions_plot_2 <- renderPlotly({
    placeholder_plot("People Never Enrolled")
  })
  
  output$person_1_journey_plot <- renderPlotly({
    placeholder_plot("Person 1 Pathway")
  })
  
  output$person_2_journey_plot <- renderPlotly({
    placeholder_plot("Person 2 Pathway")
  })
  
  output$person_3_journey_plot <- renderPlotly({
    placeholder_plot("Person 3 Pathway")
  })
  
  ##Clients of Numbers----------------
  
  #Make a plot you can hover over
  ##PLOTLY EXAMPLE 1: line chart
  ##the text shown on hover is the label_text column (built when the data was made, can also mutate it here)
  output$numbers_plot <- renderPlotly({
    ggplotly(
      ggplot(
        numbers_df,
        aes(
          x = date,
          y = active_clients,
          label = label_text #column in df or can mutate
        )
      ) +
        geom_line(color = "#012169") +
        theme_minimal() +
        labs(
          x = "Month",
          y = "Active clients",
          title = "Active Clients by Month",
          caption = "Source: PLACEHOLDER"
        ),
      tooltip = c("label")
    ) |>
      style(hovertemplate = paste0(numbers_df$label_text, "<extra></extra>"))
  })
  
  output$numbers_table <- renderTable({
    #make df or call one
    
    #code to make table e.g.
    numbers_df |>
      slice_max(date, n = 1) |>
      mutate(Month = format(date, "%b %Y")) |>
      select(Month, `Active Clients` = active_clients)
  })
  
  ##Demographics----------------
  
  ##PLOTLY EXAMPLE 2: bar chart that changes with the radio buttons
  ##R may print "Ignoring unknown aesthetics: label", that's fine, plotly still uses it for the hover text
  output$demo_plot <- renderPlotly({
    ggplotly(
      ggplot(
        demo_filtered(),
        aes(
          x = age_group,
          y = n,
          label = label_text
        )
      ) +
        geom_col(fill = "#012169") +
        theme_minimal() +
        labs(
          x = "Age Group",
          y = "People",
          title = paste("Age Groups:", input$demo_pop),
          caption = "Groups under 10 people are hidden. Source: PLACEHOLDER"
        ),
      tooltip = c("label")
    )
  })
  
  #Funding Sources----------------
  
  #Make an interactive table
  output$funding_table <- DT::renderDT(
    funding_filtered(),
    server = TRUE,
    selection = "single"
  )
  
  output$funding_plot <- renderPlotly({
    placeholder_plot("PLACEHOLDER: funding mix over time / end reasons by funding")
  })
}

shinyApp(ui = ui, server = server)