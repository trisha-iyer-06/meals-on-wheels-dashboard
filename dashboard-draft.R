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
source("Margaret_Dashboard_Plots/margaret_setup.R")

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

clients <- read_csv("Clean-Data/clients.csv")
waitlist_all <- read_csv("Clean-Data/waitlist_all_clean.csv")

funding_options <- clients |> distinct(funding_category) |> pull()
meal_options <- clients |> distinct(simple_meal_type) |> pull()
race_options <- clients |> distinct(race_simple) |> pull()

# for real maps with sf:
# zcta_shapes <- tidycensus::get_acs(geography = "zcta", variables = "B01001_001", geometry = TRUE)
# geo_sf <- zcta_shapes |> left_join(geo_df, by = c("GEOID" = "zip"))
# save the joined/simplified sf object with saveRDS() so the app loads it instead of downloading each time

# UI -----

mow_theme <- bs_theme(
  bootswatch = "journal",
  bg = "#FFFFFF",
  fg = "#000000",
  primary = "#52B5C2", # light blue 
  secondary = "#B2CF53", # green
  info = "#143850", # dark blue
  success = "#14374F", # gray
  warning = "#E7C948", # yellow
  danger = "#AC3F7A" # magenta
)

ui <- fluidPage(
  theme = mow_theme, #! theme: customize with meals on wheels colors
  navset_tab(
    
    ## Tab 1: GEOGRAPHY ----
    # ! her comments: can we overlay (in a different color) MOW clients overlaid with the public health information on a map
    nav_panel(
      "Geography",
      tags$h2("Where we serve"), # an HTML header, can change to h3 for different size etc.
      
      #top: 2 columns
      #panel for inputs on the left, stack two maps on the right
      sidebarLayout(
        sidebarPanel(
          width = 4,
          input_switch(
            "geo_layer",
            "Show waitlist members (on) / clients (off)"
          ),
          selectInput(
            "map_color_layer",
            label = "Variable of interest to map",
            choices = c("Absolute counts served", "% of population served",
                        "Length of time waiting"),
            selected = "% of population served"
          ),
          selectInput(
            "map_program_type",
            label = "MOW Program Offered",
            choices = meal_options,
            selected = "Hot Lunch"
          ),
          selectInput(
            "health_stat_type",
            label = "Health statistic of interest to map",
            choices = c("911 calls", "ER visits"), #! to update later
            selected = "911 calls"
          )
        ),
        mainPanel(
          width = 8,
          plotlyOutput("map_mow_clients", height = "400"), #MOW data
          plotlyOutput("map_durham_health", height = "400px") #public data
        )
      ),
      
      #bottom: row by row
      fluidRow(
        column(12, tags$p("Some other statistics"))
      ),
      fluidRow(
        column(
          12,
          tabsetPanel(
            tabPanel(
              "Summary Statistic graph 1",
              plotlyOutput("geography_plot_1", height = "300px")
            ),
            tabPanel(
              "Summary Statistic graph 2",
              plotlyOutput("geography_plot_2", height = "300px")
            ),
            tabPanel(
              "Summary Statistic Table",
              DT::dataTableOutput("geography_stat_table") #was plotlyOutput, a table needs a table output
            )
          )
        )
      ),
      fluidRow(
        column(12, DT::dataTableOutput("geography_summary_stat_plot")) #was renderDT(), that goes in the server
      ),
      fluidRow(
        column(
          12,
          tags$h4("Notes"),
          tags$p("placeholder text")
        )
      )
    ),
    
    ## Tab 2: MOBILITY----
    nav_panel(
      "Mobility",
      tags$h2("Mobility On and Off the Waitlist"),
      fluidRow(
        column(
          6,
          radioButtons( 
            inputId = "radio", 
            label = "Sort by", 
            choices = list(
              "Overall" = "Overall",
              "Race" = "Race", 
              "Age" = "Age", 
              "Veteran" = "Veteran Status", 
              "Zipcode" = "Zipcode"
            ),
              inline = TRUE
            ), 
          textOutput("choice")
        ),
        column(6, tags$p("An Analysis of Experience on the Waitlist"))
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
    ## Tab 3: NUMBERS OF CLIENTS & DEMOGRAPHICS SERVED - MARGARET----
    
    nav_panel(
      "Clients & Demographics",
      
      tags$div(
        id = "margaret-page",
        
        tags$style(HTML("
          #margaret-page {
            max-width:1400px;
            margin:0 auto;
            padding:12px 0 30px;
          }

          #margaret-page h2,
          #margaret-page h3 {
            color:#012169;
          }

          #margaret-page h3 {
            font-size:21px;
            margin-top:0;
            line-height:1.3;
          }

          #margaret-page .margaret-card {
            background:white;
            border:1px solid #dce3eb;
            border-radius:10px;
            padding:22px;
            margin:0 0 22px;
            min-width:0;
          }

          #margaret-page .margaret-grid {
            display:grid;
            grid-template-columns:minmax(0,1fr) minmax(0,1fr);
            gap:22px;
          }

          #margaret-page .margaret-controls {
            display:flex;
            flex-wrap:wrap;
            gap:15px 35px;
            align-items:flex-start;
          }

          #margaret-page .margaret-note {
            color:#526174;
            font-size:13px;
          }

          #margaret-page .margaret-alert {
            border-left:4px solid #C38218;
            background:#fff8eb;
            padding:10px 14px;
            margin:12px 0;
          }

          #margaret-page summary {
            cursor:pointer;
            color:#012169;
            font-weight:bold;
          }

          #margaret-page details li {
            margin:8px 0;
          }

          @media(max-width:1050px) {
            #margaret-page .margaret-grid {
              grid-template-columns:minmax(0,1fr);
            }
          }
        ")),
        
        tags$h2("Who we serve"),
        
        tags$p(
          "Explore service reach and compare recorded client and applicant characteristics."
        ),
        
        
        # Plot 1: Full-width annual reach
        
        tags$div(
          class = "margaret-card",
          
          tags$h3(
            "Recorded MOW service reach by fiscal year"
          ),
          
          tags$p(
            "Each person counts once within each fiscal year. Hover over a bar for details.",
            class = "margaret-note"
          ),
          
          plotlyOutput(
            "margaret_plot_1",
            height = "380px"
          )
        ),
        
        
        # Fiscal-year selection for detailed charts
        
        tags$div(
          class = "margaret-card",
          
          selectInput(
            "margaret_fy",
            "Fiscal year for the charts below",
            
            choices = margaret_year_choices,
            selected = margaret_default_fy
          ),
          
          uiOutput("margaret_period_summary"),
          
          tags$p(
            "The selected fiscal year applies to all detailed charts below. Annual reach above always shows all available years.",
            class = "margaret-note"
          )
        ),
        
        
        # Plots 2 and 3: Side by side on wider screens
        
        tags$div(
          class = "margaret-grid",
          
          tags$div(
            class = "margaret-card",
            
            tags$h3(
              "Types of MOW support received"
            ),
            
            radioButtons(
              "margaret_support_display",
              "Display",
              
              choices = c(
                "Number" = "count",
                "Percentage" = "share"
              ),
              
              selected = "count",
              inline = TRUE
            ),
            
            plotlyOutput(
              "margaret_plot_2",
              height = "560px"
            ),
            
            tags$p(
              "People can receive multiple types of support. Percentages use all people served and can total more than 100%.",
              class = "margaret-note"
            )
          ),
          
          tags$div(
            class = "margaret-card",
            
            tags$h3(
              "People reached by funding category"
            ),
            
            radioButtons(
              "margaret_funding_display",
              "Display",
              
              choices = c(
                "Number" = "count",
                "Percentage" = "share"
              ),
              
              selected = "count",
              inline = TRUE
            ),
            
            plotlyOutput(
              "margaret_plot_3",
              height = "560px"
            ),
            
            tags$p(
              "People can appear in multiple funding categories. Percentages use all people served and can total more than 100%.",
              class = "margaret-note"
            )
          )
        ),
        
        
        # Plots 4 and 5: Combined demographics chart
        
        tags$div(
          class = "margaret-card",
          
          tags$h3("Population demographics"),
          
          tags$div(
            class = "margaret-controls",
            
            radioButtons(
              "margaret_demo_measure",
              "Compare by",
              
              choices = c(
                "Age" = "age",
                "Race / ethnicity" = "race"
              ),
              
              selected = "age",
              inline = TRUE
            ),
            
            radioButtons(
              "margaret_demo_display",
              "Display",
              
              choices = c(
                "Percentage" = "share",
                "Number" = "count"
              ),
              
              selected = "share",
              inline = TRUE
            ),
            
            checkboxGroupInput(
              "margaret_demo_populations",
              "Populations",
              
              choices = c(
                "Served",
                "Waitlisted"
              ),
              
              selected = c(
                "Served",
                "Waitlisted"
              ),
              
              inline = TRUE
            )
          ),
          
          uiOutput("margaret_demo_note"),
          
          uiOutput("margaret_demo_chart")
        ),
        
        
        # Plot 6: Veteran/spouse status
        
        tags$div(
          class = "margaret-card",
          
          tags$h3(
            "Veteran and spouse status in client records"
          ),
          
          tags$div(
            class = "margaret-controls",
            
            radioButtons(
              "margaret_veteran_measure",
              "Show",
              
              choices = c(
                "Veteran status" =
                  "Recorded veteran status",
                
                "Spouse of veteran" =
                  "Recorded spouse-of-veteran status"
              ),
              
              selected = "Recorded veteran status",
              inline = TRUE
            ),
            
            radioButtons(
              "margaret_veteran_display",
              "Display",
              
              choices = c(
                "Number" = "count",
                "Percentage" = "share"
              ),
              
              selected = "count",
              inline = TRUE
            )
          ),
          
          plotlyOutput(
            "margaret_plot_6",
            height = "310px"
          ),
          
          tags$p(
            "Both measures use all people served in the selected fiscal year. Veteran and spouse status can overlap. These are recorded profile fields, not dated assessments. Veteran status is unavailable for the complete waitlist.",
            class = "margaret-note"
          )
        ),
        
        
        # Expandable explanatory notes
        
        uiOutput("margaret_data_notes")
      )
    ),
    
    ## Tab 4: FUNDING SOURCES----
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
    ),
    ##Tab 5: FINAL RECOMMENDATIONS ----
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
    
    ##Tab 6: ABOUT----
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
  
  # demo_filtered <- reactive({
  #   demo_df |> filter(group_type == input$demo_pop) #why we need the reactive element
  # })
  # 
  # 
  # served_in_year <- function(start, end, year) {
  #   fy_start <- as.Date(paste0(year - 1, "-07-01"))
  #   fy_end   <- as.Date(paste0(year, "-06-30"))
  #   
  #   !is.na(start) &
  #     start <= fy_end &
  #     (is.na(end) | end >= fy_start)
  # }
  # 
  # funding_df <- clients |>
  #   dplyr::select(
  #     funding, service_end_reason,
  #     service_start_date, service_end_date
  #   ) |>
  #   dplyr::mutate(
  #     service_start_date = as.Date(service_start_date),
  #     service_end_date   = as.Date(service_end_date),
  #     service_end_year   = lubridate::year(service_end_date),
  #     
  #     service_end_date_display = dplyr::if_else(
  #       is.na(service_end_date),
  #       "Ongoing",
  #       as.character(service_end_date)
  #     ),
  #     service_end_year_display = dplyr::if_else(
  #       is.na(service_end_year),
  #       "Ongoing",
  #       as.character(service_end_year)
  #     ),
  #     
  #     funding_type = dplyr::case_when(
  #       stringr::str_detect(funding, stringr::regex("DSS", ignore_case = TRUE)) ~ "Government Funding",
  #       stringr::str_detect(funding, stringr::regex("Durham County Food Security Grant|MOWA 2026", ignore_case = TRUE)) ~ "Grant Funding",
  #       stringr::str_detect(funding, stringr::regex("Donor Funded_2 Weeks|Unfunded Emergency Meals", ignore_case = TRUE)) ~ "Emergency Funding",
  #       stringr::str_detect(funding, stringr::regex("Donor Funded", ignore_case = TRUE)) ~ "Donor Funding",
  #       stringr::str_detect(funding, stringr::regex("Private", ignore_case = TRUE)) ~ "Private Funding",
  #       stringr::str_detect(funding, stringr::regex("Weekend Meal Program|Donated Ensure", ignore_case = TRUE)) ~ "Additional Service",
  #       is.na(funding) ~ "Unknown",
  #       TRUE ~ "Other"
  #     ),
  #     
  #     served_2022 = served_in_year(service_start_date, service_end_date, 2022),
  #     served_2023 = served_in_year(service_start_date, service_end_date, 2023),
  #     served_2024 = served_in_year(service_start_date, service_end_date, 2024),
  #     served_2025 = served_in_year(service_start_date, service_end_date, 2025),
  #     served_2026 = served_in_year(service_start_date, service_end_date, 2026)
  #   )
  # 
  # funding_filtered_by_year <- reactive({
  #   year <- sub("^FY", "", as.character(input$funding_fy))
  #   served_col <- paste0("served_", year)
  #   
  #   req(served_col %in% names(funding_df))
  #   
  #   funding_df |>
  #     dplyr::filter(.data[[served_col]]) |>
  #     dplyr::count(funding_type, name = "People") |>
  #     dplyr::rename(`Funding Group` = funding_type)
  # })
  
  ## Geography----------------
  
  #Make a map (placeholder until the sf object is ready)
  ##swap in geo_sf and geom_sf() once the ZIP shapes are joined; input$geo_layer picks which data to show
  output$map_mow_clients <- renderPlotly({
    placeholder_plot("PLACEHOLDER: map of clients/waitlisted people per 1,000 adults 60+ by ZIP")
  })
  
  output$map_durham_health <- renderPlotly({
    placeholder_plot("PLACEHOLDER: map of 911 calls/other metrics per 1,000 adults 60+ by ZIP")
    #use alpha to make color layers by different events (ER visits, 911 calls, etc.) translucent
    #use input from sidebar panel to select one specific health metric, default: all
    #filter(health_type == input$)
  })
  
  output$geography_plot_1 <- renderPlotly({
    placeholder_plot("PLACEHOLDER: descriptive summary stat 1 goes here")
  })
  
  output$geography_plot_2 <- renderPlotly({
    placeholder_plot("PLACEHOLDER: descriptive summary stat 2 goes here")
  })
  
  output$geography_stat_table <- renderDT(
    data.frame(metric = "PLACEHOLDER", value = NA),
    rownames = FALSE,
    options = list(dom = "t") #hides the search box/paging for a tiny table
  )
  
  ##Mobility----------------
  
  output$choice <- renderText({
    input$radio
  })
  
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
  
  ## Clients and Demographics ----
  
  margaret_selected <- reactive({
    req(input$margaret_fy)
    
    selected <- margaret_bundle$by_fy[[input$margaret_fy]]
    
    validate(
      need(
        !is.null(selected),
        "No prepared summary for this fiscal year."
      )
    )
    
    selected
  })
  
  
  output$margaret_period_summary <- renderUI({
    tags$p(
      margaret_selected()$context$population_subtitle
    )
  })
  
  
  output$margaret_data_notes <- renderUI({
    context <- margaret_selected()$context
    
    tags$details(
      class = "margaret-card",
      
      tags$summary(
        "Definitions and data notes"
      ),
      
      tags$ul(
        tags$li(context$service_note),
        
        tags$li(context$overlap_note),
        
        tags$li(context$comparison_note),
        
        tags$li(
          "Client-funded includes Private Pay, Private Pay SNAP, and Private Pay PACE."
        ),
        
        tags$li(
          "Unusable or conflicting dates of birth remain unknown."
        ),
        
        tags$li(
          "Multiple recorded race/ethnicity identities are grouped together. Ambiguous Native A/A entries are treated as unknown."
        ),
        
        tags$li(
          "Unknown categories remain in the percentage denominators. Hiding a population does not change the other population's percentages."
        ),
        
        tags$li(
          "Any values flagged as hidden in the saved summaries remain suppressed in both labels and hover text."
        )
      )
    )
  })
  ### Plot 1: Annual Service Reach ----
  
  output$margaret_plot_1 <- renderPlotly({
    margaret_annual_plot()
  })
  ### Plot 2: Types of Support ----
  
  output$margaret_plot_2 <- renderPlotly({
    req(input$margaret_support_display)
    
    margaret_bar_plot(
      margaret_selected()$data$plot_2,
      
      display = input$margaret_support_display
    )
  })
  ### Plot 3: Funding Categories ----
  
  output$margaret_plot_3 <- renderPlotly({
    req(input$margaret_funding_display)
    
    margaret_bar_plot(
      margaret_selected()$data$plot_3,
      
      display = input$margaret_funding_display
    )
  })
  ### Plots 4 and 5: Combined Demographic Comparison ----
  
  output$margaret_demo_chart <- renderUI({
    req(input$margaret_demo_measure)
    
    plotlyOutput(
      "margaret_plot_4",
      
      height = if (input$margaret_demo_measure == "age") {
        "480px"
      } else {
        "800px"
      }
    )
  })
  
  
  output$margaret_demo_note <- renderUI({
    req(input$margaret_demo_measure)
    
    context <- margaret_selected()$context
    
    tags$div(
      class = "margaret-note",
      
      tags$p(
        context$comparison_note
      ),
      
      tags$p(
        "Percentages use each population's full total, including unknown categories. Waitlisted counts represent distinct applicant IDs."
      ),
      
      if (input$margaret_demo_measure == "age") {
        tags$p(
          paste(
            "Age calculated as of",
            context$age_reference
          )
        )
      }
    )
  })
  
  
  output$margaret_plot_4 <- renderPlotly({
    req(
      input$margaret_demo_measure,
      input$margaret_demo_display
    )
    
    validate(
      need(
        length(input$margaret_demo_populations) > 0,
        "Select at least one population above."
      )
    )
    
    plot_name <- if (input$margaret_demo_measure == "age") {
      "plot_4"
    } else {
      "plot_5"
    }
    
    d <- margaret_selected()$data[[plot_name]]
    
    d <- d[
      as.character(d$population) %in%
        input$margaret_demo_populations,
      ,
      drop = FALSE
    ]
    
    margaret_bar_plot(
      d,
      
      display = input$margaret_demo_display,
      
      grouped = TRUE
    )
  })
  ### Plot 6: Veteran and Spouse Status ----
  
  output$margaret_plot_6 <- renderPlotly({
    req(
      input$margaret_veteran_measure,
      input$margaret_veteran_display
    )
    
    d <- margaret_selected()$data$plot_6
    
    d <- d[
      as.character(d$measure) ==
        input$margaret_veteran_measure,
      ,
      drop = FALSE
    ]
    
    d$category <- d$status
    
    margaret_bar_plot(
      d,
      
      display = input$margaret_veteran_display
    )
  })
  
  #Funding Sources----------------
  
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
  
  #Make an interactive table
  # output$funding_table <- DT::renderDT(
  #   funding_df |>
  #     dplyr::select(-service_end_date, -service_end_year) |>
  #     DT::datatable(),
  #   server = TRUE,
  #   selection = "single"
  # )
  # 
  # output$funding_plot <- renderPlotly({
  #   placeholder_plot("PLACEHOLDER: funding mix over time / end reasons by funding")
  # })
}

shinyApp(ui = ui, server = server)