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
library(leaflet) #for if we want to make maps interactive later

# Data import -----
# Load in data that is already cleaned/wrangled with EDA code in other files 
# save these from the EDA scripts with saveRDS(), then read them in here, e.g.
# ex. numbers_df <- readRDS("data/numbers_by_month.rds")
#source("Margaret_Dashboard_Plots/margaret_setup.R")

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

funding_options <- c("All", clients |> 
  filter(!is.na(funding_category)) |> 
  distinct(funding_category) |> 
  pull())

meal_options <- c("All", clients |> 
  filter(!is.na(simple_meal_type)) |>
  distinct(simple_meal_type) |> 
  pull())

race_options <- c("All", clients |> 
  filter(!is.na(race_simple)) |>
  distinct(race_simple) |> 
  pull())

health_options <- c("Total Population" = "total_population",
                   "Population 65-plus" = "population_65_plus",
                   "Food Insecure Population" = "food_insecure_population",
                   "Food Insecure Population Ineligible for SNAP Assistance" =
                     "food_insecure_population_ineligible_for_snap_assistance",
                   "Population Receiving SNAP Benefits" =
                     "population_receiving_snap_benefits",
                   "Population per Primary Care Clinician (2025)"= 
                     "ratio_of_population_to_primary_care_clinicians_2025"
                   )

# for real maps with sf:
# zcta_shapes <- tidycensus::get_acs(geography = "zcta", variables = "B01001_001", geometry = TRUE)
# geo_sf <- zcta_shapes |> left_join(geo_df, by = c("GEOID" = "zip"))
# save the joined/simplified sf object with saveRDS() so the app loads it instead of downloading each time

# UI -----

ui <- fluidPage(
  theme = bslib::bs_theme(version = 5, bootswatch = "morph"),
  navset_tab(
    
    ## Tab 1: GEOGRAPHY ----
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
            choices = health_options,
            selected = "Population Age 65+"
          )
        ),
        mainPanel(
          width = 8,
          plotlyOutput("map_mow_clients", height = "400px"), #MOW data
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
    
    ## Tab 2: MOBILITY ----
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
    ## Tab 3: NUMBERS OF CLIENTS & DEMOGRAPHICS SERVED - MARGARET ----
    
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
    
    ## Tab 4: FUNDING SOURCES ----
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
  
  funding_filtered <- reactive({
    funding_df |>
      filter(fy == input$funding_fy) |>
      select(`Funding Group` = funding_group, `People` = n)
  })
  
  ## Geography----------------
  
  geo_people <- reactive({
    if (isTRUE(input$geo_layer)) {
      # switch ON = waitlist
      waitlist_all |>
        transmute(person_id = waitlist_id,                          # PLACEHOLDER
                  zip = str_remove(as.character(zip), "-.*"),       # PLACEHOLDER
                  months_on_waitlist = months_on_waitlist)          # PLACEHOLDER
    } else {
      # switch OFF = clients, filtered to the chosen program.
      # NOTE: this assumes the program filter should apply to clients only,
      # since I don't know if waitlist_all has a meal type column.
      clients |>
        filter(simple_meal_type == input$map_program_type) |>
        transmute(person_id = client_id,                            # PLACEHOLDER
                  zip = str_remove(as.character(residential_zipcode), "-.*"),
                  months_on_waitlist = NA_real_)
    }
  })
  
  geo_zip_data <- reactive({
    validate(need(
      !(input$map_color_layer == "Length of time waiting" && !isTRUE(input$geo_layer)),
      "Length of time waiting only applies to the waitlist. Turn the switch on."
    ))
    
    agg <- geo_people() |>
      group_by(zip) |>
      summarize(n = n_distinct(person_id),
                median_wait = median(months_on_waitlist, na.rm = TRUE),
                .groups = "drop") |>
      left_join(nc_pop_by_zcta, by = c("zip" = "zcta")) |>
      mutate(
        value = case_when(
          input$map_color_layer == "Absolute counts served"   ~ suppress_small(n),
          input$map_color_layer == "% of population served"   ~ ifelse(n < 10, NA, n / pop_2020_census * 100),
          input$map_color_layer == "Length of time waiting"   ~ ifelse(n < 10, NA, median_wait)
        ),
        tip = paste0("ZIP ", zip,
                     "<br>People: ", ifelse(n < 10, "<10 (hidden)", n),
                     "<br>Value: ", ifelse(is.na(value), "hidden", round(value, 2)))
      )
    
    nc_zctas |> inner_join(agg, by = c("geoid20" = "zip"))
  })
  
  output$map_mow_clients <- renderPlotly({
    d <- geo_zip_data()
    req(nrow(d) > 0)
    
    legend_lab <- switch(input$map_color_layer,
                         "Absolute counts served" = "People",
                         "% of population served" = "% of ZIP pop.",
                         "Length of time waiting" = "Median months")
    
    bb <- st_bbox(d)
    
    p <- ggplot() +
      geom_sf(data = nc_zctas, fill = "grey95", color = "white", linewidth = 0.1) +
      geom_sf(data = d, aes(fill = value, text = tip), color = "white", linewidth = 0.2) +
      scale_fill_viridis_c(na.value = "grey70", name = legend_lab) +
      coord_sf(xlim = bb[c("xmin", "xmax")], ylim = bb[c("ymin", "ymax")]) +
      theme_void()
    
    ggplotly(p, tooltip = "text")
  })
  
  output$map_durham_health <- renderPlotly({
    col <- input$health_stat_type                    # a column name (see health_options)
    lab <- names(health_options)[health_options == col]
    
    # your columns were <chr>; convert here so the fill is numeric
    d <- demo_by_county |>
      mutate(value = parse_number(as.character(.data[[col]])),
             tip = paste0(county, " County<br>", lab, ": ", comma(value)))
    
    p <- ggplot(d) +
      geom_sf(aes(fill = value, text = tip), color = "white", linewidth = 0.2) +
      geom_sf(data = filter(d, county == "Durham"),
              fill = NA, color = "black", linewidth = 0.6) +
      scale_fill_viridis_c(option = "magma", direction = -1,
                           na.value = "grey80", name = lab) +
      theme_void()
    
    ggplotly(p, tooltip = "text")
  })
  
  
  output$geography_plot_1 <- renderPlot({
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