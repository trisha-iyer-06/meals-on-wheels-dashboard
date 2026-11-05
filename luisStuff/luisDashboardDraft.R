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
        column(8, tags$p("Click on a Funding Type to see the distribution below"))
      ),
      fluidRow(
        # column(6, DT::dataTableOutput("funding_table")),
        column(6, plotly::plotlyOutput("funding_plot", height = "300px", width = "800px"))
      ),
      tags$h3("Selected Funding Type"),
      plotly::plotlyOutput("funding_detail_plot", height = "300px"),
      #----------------------------------------------------------------#
      tags$h2("Funding Sources Across Years"),
      # fluidRow(
      #   column(
      #     4,
      #     selectInput(
      #       "funding_fy",
      #       label = "Funding Type",
      #       choices = c("Private", "Public"),
      #       selected = "FY26"
      #     )
      #   ),
      #   column(8, tags$p("PLACEHOLDER: one sentence on the funding mix."))
      # ),
      # fluidRow(
      #   column(6, DT::dataTableOutput("funding_table")),
      #   column(6, plotlyOutput("funding_plot", height = "300px"))
      # )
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
        stringr::str_detect(funding, stringr::regex("DSS|CAPS|APS|PACE|Commodity Supplemental Food Program", ignore_case = TRUE)) ~ "Government Funding",
        stringr::str_detect(funding, stringr::regex("Durham County Food Security Grant|MOWA 2026", ignore_case = TRUE)) ~ "Grant Funding",
        stringr::str_detect(funding, stringr::regex("Donor Funded_2 Weeks|Unfunded Emergency Meals|Families First CRA", ignore_case = TRUE)) ~ "Emergency Funding",
        stringr::str_detect(funding, stringr::regex("Donor Funded|Donated Goods|MacKenzie Scott Donation", ignore_case = TRUE)) ~ "Donor Funding",
        stringr::str_detect(funding, stringr::regex("Private|Client Signature", ignore_case = TRUE)) ~ "Private Funding",
        stringr::str_detect(funding, stringr::regex("Weekend Meal Program|Donated Ensure", ignore_case = TRUE)) ~ "Additional Service",
        stringr::str_detect(funding, stringr::regex("Peas|MOW NC_NC Care 360 Discharge Pilot|2025 Trinity Ave_WL Pantry", ignore_case = TRUE)) ~ "Local Programs",
        is.na(funding) ~ "Unknown",
        TRUE ~ "Other"
      ),
      
      served_22 = served_in_year(service_start_date, service_end_date, 2022),
      served_23 = served_in_year(service_start_date, service_end_date, 2023),
      served_24 = served_in_year(service_start_date, service_end_date, 2024),
      served_25 = served_in_year(service_start_date, service_end_date, 2025),
      served_26 = served_in_year(service_start_date, service_end_date, 2026)
    )
  
  funding_filtered_by_year <- reactive({
    year <- sub("^FY", "", as.character(input$funding_fy))
    served_col <- paste0("served_", year)
    
    req(served_col %in% names(funding_df))
    
    funding_df |>
      dplyr::filter(.data[[served_col]]) |>
      dplyr::count(funding_type, name = "People") |>
      dplyr::rename('Funding Group' = funding_type)
  })
  
  output$funding_chart <- plotly::renderPlotly({
    year <- sub("^FY", "", as.character(input$funding_fy))
    served_col <- paste0("served_", year)
    
    shiny::req(served_col %in% names(funding_df))
    
    chart_data <- funding_df |>
      dplyr::filter(.data[[served_col]]) |>
      dplyr::count(funding_type, funding, name = "records")
    
    plotly::plot_ly(
      chart_data,
      x = ~funding_type,
      y = ~records,
      color = ~funding,
      type = "bar"
    ) |>
      plotly::layout(
        barmode = "stack",
        xaxis = list(title = "Funding Type"),
        yaxis = list(title = "Number of Records")
      )
  })
  
  
  output$funding_plot <- plotly::renderPlotly({
    year <- sub("^FY", "", input$funding_fy)
    served_col <- paste0("served_", year)  # FY26 -> served_26
    
    shiny::req(served_col %in% names(funding_df))
    
    chart_data <- funding_df |>
      dplyr::filter(.data[[served_col]]) |>
      dplyr::count(funding_type, funding, name = "records")
    
    group_order <- chart_data |>
      dplyr::summarise(total = sum(records), .by = funding_type) |>
      dplyr::arrange(dplyr::desc(total)) |>
      dplyr::pull(funding_type)
    
    sources <- sort(unique(chart_data$funding))
    
    p <- plotly::plot_ly(source = "funding_main")
    
    for (group in group_order) {
      segments <- chart_data |>
        dplyr::filter(funding_type == group) |>
        dplyr::arrange(dplyr::desc(records), funding)
      
      for (i in seq_len(nrow(segments))) {
        p <- plotly::add_trace(
          p,
          x = group,
          y = segments$records[i],
          type = "bar",
          name = as.character(segments$funding[i]),
          marker = list(
            color = c("#52B5C2", "#B2CF53")[(i - 1) %% 2 + 1]
          ),
          hovertext = paste0(
            "Funding Source: ", segments$funding[i],
            "<br>Count: ", segments$records[i]
          ),
          hoverinfo = "text",
          showlegend = FALSE
        )
      }
    }
    
    p |>
      plotly::layout(
        barmode = "stack",
        xaxis = list(
          title = "Funding Type",
          categoryorder = "array",
          categoryarray = group_order
        ),
        yaxis = list(title = "Number of Records"),
        hoverlabel = list(
          bgcolor = "#143850",
          font = list(color = "#FFFFFF")
        )
      ) |>
      plotly::event_register("plotly_click")
  })
  
  output$funding_detail_plot <- plotly::renderPlotly({
    click <- plotly::event_data("plotly_click", source = "funding_main")
    shiny::req(click)
    
    selected_group <- as.character(click$x)
    year <- sub("^FY", "", input$funding_fy)
    served_col <- paste0("served_", year)  # FY26 -> served_26
    
    shiny::req(served_col %in% names(funding_df))
    shiny::req(selected_group %in% funding_df$funding_type)
    
    detail_data <- funding_df |>
      dplyr::filter(.data[[served_col]], funding_type == selected_group) |>
      dplyr::count(funding, name = "records") |>
      dplyr::arrange(dplyr::desc(records))
    
    plotly::plot_ly(
      detail_data,
      x = ~records,
      y = ~funding,
      type = "bar",
      orientation = "h"
    ) |>
      plotly::layout(
        title = paste(selected_group, input$funding_fy),
        xaxis = list(title = "Number of Records"),
        yaxis = list(
          title = "Funding",
          categoryorder = "array",
          categoryarray = rev(detail_data$funding)
        )
      )
  })

  
  #Funding Sources----------------
  
  #Make an interactive table
  # output$funding_table <- DT::renderDT(
  #   funding_df |>
  #     dplyr::select(-service_end_date, -service_end_year) |>
  #     DT::datatable(),
  #   server = TRUE,
  #   selection = "single"
  # )
}

shinyApp(ui = ui, server = server)