# IDEAS FOR PAGE
# 2 Graphs (Segmented Bar Plots), with 5 different versions for different FYs
# 1) Amount of money coming from each source
# -Split into bars by different broad category (private funding, public funding, etc.)
# -Segmented by individual source
# 2) Funding sources of people who left the program
# -Same categories as other graph, plus a non-funding category (dying/leaving the county, etc.)
# 
# To look at changes in funding sources over years
# Data table can either be the same data as the graphs
#   Or put all of the data for one funding source together to see change over time more easily
#   Or line graph over the years (with ability to click on funding type to isolate it)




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
      tags$h2("Funding Splits by Year"),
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
      ),
      #----------------------------------------------------------------#
      tags$h2("Funding Sources Across Years"),
      fluidRow(
        column(
          4,
          selectInput(
            "funding_fy",
            label = "Funding Type",
            choices = c("Private", "Public"),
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
  
  
  served_in_year <- function(start, end, year) {
    fy_start <- as.Date(paste0(year - 1, "-07-01"))
    fy_end   <- as.Date(paste0(year, "-06-30"))
    
    !is.na(start) &
      start <= fy_end &
      (is.na(end) | end >= fy_start)
  }
  
  funding_df <- clients |>
    dplyr::select(
      funding, service_end_reason,
      service_start_date, service_end_date
    ) |>
    dplyr::mutate(
      service_start_date = as.Date(service_start_date),
      service_end_date   = as.Date(service_end_date),
      service_end_year   = lubridate::year(service_end_date),
      
      service_end_date_display = dplyr::if_else(
        is.na(service_end_date),
        "Ongoing",
        as.character(service_end_date)
      ),
      service_end_year_display = dplyr::if_else(
        is.na(service_end_year),
        "Ongoing",
        as.character(service_end_year)
      ),
      
      funding_type = dplyr::case_when(
        stringr::str_detect(funding, stringr::regex("DSS", ignore_case = TRUE)) ~ "Government Funding",
        stringr::str_detect(funding, stringr::regex("Durham County Food Security Grant|MOWA 2026", ignore_case = TRUE)) ~ "Grant Funding",
        stringr::str_detect(funding, stringr::regex("Donor Funded_2 Weeks|Unfunded Emergency Meals", ignore_case = TRUE)) ~ "Emergency Funding",
        stringr::str_detect(funding, stringr::regex("Donor Funded", ignore_case = TRUE)) ~ "Donor Funding",
        stringr::str_detect(funding, stringr::regex("Private", ignore_case = TRUE)) ~ "Private Funding",
        stringr::str_detect(funding, stringr::regex("Weekend Meal Program|Donated Ensure", ignore_case = TRUE)) ~ "Additional Service",
        is.na(funding) ~ "Unknown",
        TRUE ~ "Other"
      ),
      
      served_2022 = served_in_year(service_start_date, service_end_date, 2022),
      served_2023 = served_in_year(service_start_date, service_end_date, 2023),
      served_2024 = served_in_year(service_start_date, service_end_date, 2024),
      served_2025 = served_in_year(service_start_date, service_end_date, 2025),
      served_2026 = served_in_year(service_start_date, service_end_date, 2026)
    )
  
  funding_filtered_by_year <- reactive({
    year <- sub("^FY", "", as.character(input$funding_fy))
    served_col <- paste0("served_", year)
    
    req(served_col %in% names(funding_df))
    
    funding_df |>
      dplyr::filter(.data[[served_col]]) |>
      dplyr::count(funding_type, name = "People") |>
      dplyr::rename(`Funding Group` = funding_type)
  })

  
  #Funding Sources----------------
  
  #Make an interactive table
  output$funding_table <- DT::renderDT(
    funding_df |>
      dplyr::select(-service_end_date, -service_end_year) |>
      DT::datatable(),
    server = TRUE,
    selection = "single"
  )
  
  output$funding_plot <- renderPlotly({
    placeholder_plot("PLACEHOLDER: funding mix over time / end reasons by funding")
  })
}

shinyApp(ui = ui, server = server)