# IDEAS FOR PAGE
# 2 Graphs (Segmented Bar Plots), with 5 different versions for different FYs
# 1) Amount of money coming from each source
# -Split into bars by different broad category (private funding, public funding, etc.)
# -Segmented by individual source
# 2) Funding sources of people who left the program
# -Same categories as other graph, plus a non-funding category (dying/leaving the county, etc.)
# 
# Data table can either be the same data as the graphs
#   Or put all of the data for one funding source together to see change over time more easily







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