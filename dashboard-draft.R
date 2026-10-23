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
    # Tab 3: NUMBERS OF CLIENTS & DEMOGRAPHICS SERVED - MARGARET
    nav_panel(
      "Clients & Demographics",
      
      tags$h2("Who we serve"),
      
      tabsetPanel(
        id = "margaret_subtabs",
        
        tabPanel(
          "Numbers of Clients",
          
          tags$br(),
          plotOutput("margaret_plot_1", height = "600px"),
          
          tags$hr(),
          plotOutput("margaret_plot_2", height = "650px"),
          
          tags$hr(),
          plotOutput("margaret_plot_3", height = "750px")
        ),
        
        tabPanel(
          "Demographics Served",
          
          tags$br(),
          plotOutput("margaret_plot_4", height = "700px"),
          
          tags$hr(),
          plotOutput("margaret_plot_5", height = "1000px"),
          
          tags$hr(),
          plotOutput("margaret_plot_6", height = "750px")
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
  
  ## Clients and Demographics ----
  
  ### Plot 1: Annual Service Reach----
  
  output$margaret_plot_1 <- renderPlot({
    
    ggplot(
      margaret_data$plot_1,
      aes(x = period_label, y = n_plot)
    ) +
      geom_col(
        fill = "#012169",
        width = 0.65
      ) +
      
      geom_text(
        aes(label = count_label),
        vjust = -0.5,
        size = 4
      ) +
      
      scale_x_discrete(
        labels = function(x) str_wrap(x, 19)
      ) +
      
      scale_y_continuous(
        labels = label_comma(),
        expand = expansion(mult = c(0, 0.13))
      ) +
      
      labs(
        title = "Recorded MOW service reach by fiscal year",
        
        subtitle = "Each person counts once within each fiscal year.",
        
        x = "Fiscal year (July-June)",
        y = "Distinct people",
        
        caption = margaret_caption(
          margaret_context$service_note,
          "FY26 is partial and is not directly comparable with a full fiscal year."
        )
      ) +
      
      margaret_theme() +
      
      theme(
        axis.title.y = element_text()
      )
  })
  
  ### Plot 2: Types of Support ----
  
  output$margaret_plot_2 <- renderPlot({
    
    margaret_count_plot(
      data = margaret_data$plot_2,
      
      title = "Types of MOW support received",
      
      subtitle = paste0(
        margaret_context$period_title,
        " | ",
        comma(margaret_context$total_served),
        " distinct people served"
      ),
      
      caption = margaret_caption(
        margaret_context$overlap_note,
        margaret_context$service_note
      ),
      
      headroom = 0.32
    )
  })
  
  ### Plot 3: Funding Categories ----
  
  output$margaret_plot_3 <- renderPlot({
    
    margaret_count_plot(
      data = margaret_data$plot_3,
      
      title = "People reached by funding category",
      
      subtitle = paste0(
        margaret_context$period_title,
        " | ",
        comma(margaret_context$total_served),
        " distinct people served"
      ),
      
      caption = margaret_caption(
        margaret_context$overlap_note,
        "Client-funded includes Private Pay, Private Pay SNAP, and Private Pay PACE.",
        margaret_context$service_note
      ),
      
      label_width = 27
    )
  })
  
  ### Plot 4: Age Comparison ----
  
  output$margaret_plot_4 <- renderPlot({
    
    margaret_comparison_plot(
      data = margaret_data$plot_4,
      
      title = "Age of people served and waitlisted applicants",
      
      subtitle = paste0(
        margaret_context$population_subtitle,
        "\nAge calculated as of ",
        margaret_context$age_reference
      ),
      
      caption = margaret_caption(
        margaret_context$comparison_note,
        "Unusable or conflicting DOBs remain unknown.",
        margaret_context$service_note
      )
    )
  })
  
  ### Plot 5: Race/Ethnicity Comparison ----
  
  output$margaret_plot_5 <- renderPlot({
    
    margaret_comparison_plot(
      data = margaret_data$plot_5,
      
      title = "Recorded race/ethnicity of served and waitlisted populations",
      
      subtitle = margaret_context$population_subtitle,
      
      caption = margaret_caption(
        margaret_context$comparison_note,
        "Multiple recorded identities are grouped together.",
        "Ambiguous Native A/A entries are treated as unknown.",
        margaret_context$service_note
      )
    )
  })
  
  ### Plot 6: Veteran and Spouse Status ----
  
  output$margaret_plot_6 <- renderPlot({
    
    ggplot(
      margaret_data$plot_6,
      aes(x = n_plot, y = status)
    ) +
      geom_col(
        fill = "#012169",
        width = 0.6
      ) +
      
      geom_text(
        aes(label = count_label),
        hjust = -0.08,
        size = 3.5
      ) +
      
      facet_wrap(
        ~ measure,
        ncol = 1,
        scales = "fixed"
      ) +
      
      scale_y_discrete(
        drop = FALSE
      ) +
      
      scale_x_continuous(
        labels = label_comma(),
        expand = expansion(mult = c(0, 0.35))
      ) +
      
      labs(
        title = "Veterans and spouses of veterans in client records",
        
        subtitle = paste0(
          margaret_context$period_title,
          " | ",
          comma(margaret_context$total_served),
          " distinct people served"
        ),
        
        x = "Distinct people",
        
        caption = margaret_caption(
          "Both panels use all people served in the selected FY.",
          "Veteran and spouse status can overlap.",
          "These are recorded profile fields, not dated assessments.",
          "Veteran status is unavailable for the complete waitlist.",
          margaret_context$service_note
        )
      ) +
      
      margaret_theme()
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