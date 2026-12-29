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
library(markdown)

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

# Read in main data frames ------

clients <- read_csv("Clean-Data/clients.csv")
waitlist_all <- read_csv("Clean-Data/waitlist_all_clean.csv")

## geography data only [Trisha]--------

nc_zctas <- read_rds("Geo-Data/nc_zctas.RDS")
nc_counties <- read_rds("Geo-Data/nc_counties.RDS")
nc_demo_by_county <- read_rds("Geo-Data/nc_demo_by_county.RDS")

nc_pop_by_zcta <- read_csv("Geo-Data/2020_NC_population_by_ZCTA.csv") |>
  clean_names() |>
  pivot_longer(cols = -label_grouping,
               names_to = "zcta",
               values_to = "pop_2020_census") |>
  mutate(zcta = str_remove(zcta, "zcta5_")) |>
  select(-label_grouping)

nc_zctas <- nc_zctas |>
  select(-any_of("pop_2020_census")) |>
  left_join(nc_pop_by_zcta, by = c("geoid20" = "zcta"))

clients_geo <- read_rds("Geo-Data/clients_geo.RDS")
waitlist_geo <- read_rds("Geo-Data/waitlist_geo.RDS")

map_people <- bind_rows(
  clients_geo |>
    transmute(group = "Clients",
              id = as.character(client_id),
              zip = str_extract(zip, "^\\d{5}"),
              race_simple,
              meal = simple_meal_type,
              start = as.Date(service_start_date),
              end = as.Date(service_end_date)),
  waitlist_geo |>
    transmute(group = "Waitlist",
              id = as.character(waitlist_id),
              zip = str_pad(as.character(zipcode), 5, pad = "0"),
              race_simple,
              meal = NA_character_,
              start = as.Date(paste0(fy - 1, "-07-01")),
              end = as.Date(paste0(fy, "-06-30")))
)

# race dropdown covers both datasets
race_options <- c("All", sort(unique(na.omit(c(clients_geo$race_simple,
                                               waitlist_geo$race_simple)))))

# race_options <- c("All", clients |> 
#                     filter(!is.na(race_simple)) |>
#                     distinct(race_simple) |> 
#                     pull())

funding_options <- c("All", clients |> 
                       filter(!is.na(funding_category)) |> 
                       distinct(funding_category) |> 
                       pull())

meal_options <- c("All", clients |> 
                    filter(!is.na(simple_meal_type)) |>
                    distinct(simple_meal_type) |> 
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

## Margaret read in ------

margaret_people <- readRDS("Margaret MOW Dashboard Draft/rds/plot_1_people_by_fy.rds")
margaret_support <- readRDS("Margaret MOW Dashboard Draft/rds/plot_2_support_types.rds")
margaret_funding <- readRDS("Margaret MOW Dashboard Draft/rds/plot_3_funding_categories.rds")
margaret_age <- readRDS("Margaret MOW Dashboard Draft/rds/plot_4_age.rds")
margaret_race <- readRDS("Margaret MOW Dashboard Draft/rds/plot_5_race_ethnicity.rds")
margaret_veteran <- readRDS("Margaret MOW Dashboard Draft/rds/plot_6_veteran_status.rds")

## Aven data -----
aven_across_data <- readRDS("Aven-Data/across_data_counts.rds")
aven_waitlist <- readRDS("Aven-Data/clients_waitlist_raw_aven.rds")

aven_waitlist <- aven_waitlist |>
  filter(months_on_waitlist > 0 )


# UI -----

mow_theme <- bs_theme(
  bootswatch = "minty",
  bg = "#FFFFFF",
  fg = "#000000",
  primary = "#52B5C2", # light blue 
  secondary = "#B2CF53", # green
  info = "#143850", # dark blue
  success = "#14374F", # gray
  warning = "#E7C948", # yellow
  danger = "#AC3F7A" # magenta
)

mow_colors <- bs_get_variables(mow_theme, c("primary", 
                                          "secondary", 
                                          "info", 
                                          "warning", 
                                          "danger"))

ui <- fluidPage(
  theme = mow_theme,
  tags$head(tags$style(HTML("
    body { padding-bottom: 50px; }   /* so the footer never covers page content */
    .mow-footer {
      position: fixed; bottom: 0; left: 0; width: 100%; z-index: 1000;
      background-color: #143850;      /* MOW dark blue */
      color: #FFFFFF;
      border-top: 3px solid #52B5C2;  /* MOW light blue accent */
      text-align: center;
      padding: 8px 12px;
      font-size: 0.85rem;
    }
    
        /* ---- Recommendation dropdown boxes ---- */
    details {
      background: #FFFFFF;
      border: 1px solid #E3E8EC;
      border-left: 8px solid #52B5C2;           /* box 1: MOW light blue */
      border-radius: 10px;
      margin-bottom: 14px;
      box-shadow: 0 2px 6px rgba(20, 56, 80, 0.08);
      overflow: hidden;
    }
    details:nth-of-type(2) { border-left-color: #B2CF53; }   /* box 2: green */
    details:nth-of-type(3) { border-left-color: #AC3F7A; }   /* box 3: magenta */
    details:last-of-type   { margin-bottom: 28px; }

    details > summary {
      list-style: none;                         /* hide the default triangle */
      cursor: pointer;
      position: relative;
      padding: 14px 52px 14px 18px;
      font-weight: 600;
      font-size: 1.1rem;
      color: #143850;                           /* MOW dark blue */
      background: #F2FAFB;
    }
    details > summary::-webkit-details-marker { display: none; }  /* Safari */
    details > summary::after {                  /* + / - indicator */
      content: '+';
      position: absolute;
      right: 20px; top: 50%;
      transform: translateY(-50%);
      font-size: 1.6rem; font-weight: 700;
      color: #52B5C2;
    }
    details[open] > summary::after { content: '\\2013'; }   /* en dash as a minus */
    details > summary:hover { background: #DFF1F4; }
    details[open] > summary { border-bottom: 1px solid #E3E8EC; }

    /* tint each box's header to match its accent color */
    details:nth-of-type(2) > summary { background: #F7FAEB; }
    details:nth-of-type(2) > summary:hover { background: #ECF3D2; }
    details:nth-of-type(2) > summary::after { color: #B2CF53; }
    details:nth-of-type(3) > summary { background: #FBF1F6; }
    details:nth-of-type(3) > summary:hover { background: #F5DEEA; }
    details:nth-of-type(3) > summary::after { color: #AC3F7A; }

    /* body text and links */
    details > p { padding: 0 20px; margin: 14px 0; line-height: 1.65; }
    details > p:last-child { margin-bottom: 20px; }
    details a.action-button { color: #AC3F7A; font-weight: 600; text-decoration: underline; }
  "))),
  navset_tab(
    id = "main_nav",
    
    ## Tab 1: GEOGRAPHY ----
    nav_panel(
      "Geography",
      tags$h2("Where We Serve"), # HTML header
      
      #top: 2 columns
      #panel for inputs on the left, stack two maps on the right
      sidebarLayout(
        sidebarPanel(
          width = 4,
          radioButtons(
            "map_group",
            label = "Map which group?",
            choices = c("Clients", "Waitlist"),
            selected = "Clients",
            inline = TRUE
          ),
          selectInput(
            "map_color_layer",
            label = "Variable of interest to map",
            choices = c("Absolute counts", "% of population", "Length of time waiting"),
            selected = "% of population"
          ),
          sliderInput(
            "map_fy",
            label = "Fiscal year(s)",
            min = 2022, max = 2026, value = c(2022, 2026), step = 1, sep = ""
          ),
          conditionalPanel(   # program type only applies to clients
            condition = "input.map_group == 'Clients'",
            selectInput(
              "map_program_type",
              label = "MOW Program Offered",
              choices = meal_options,
              selected = "All"
            )
          ),
          selectInput(
            "map_race",
            label = "Filter by race",
            choices = race_options,
            selected = "All"
          ),
          selectInput(
            "pop_stat",
            label = "Population statistic of interest (2026 data; county level)",
            choices = health_options,
            selected = "population_65_plus"
          )
        ),
        mainPanel(
          width = 8,
          #plotlyOutput("map_mow_clients", height = "400px"), #MOW ZCTA-level data
          div(style = "position: relative;",
              plotlyOutput("map_mow_clients", height = "400px"),
              div(style = "position: absolute; bottom: 10px; left: 10px; z-index: 10; pointer-events: none;",
                  plotOutput("map_mow_inset", width = "150px", height = "60px"))
          ), #MOW data
          plotlyOutput("map_pop_stat", height = "400px") #public county-level data
        )
      ),
      
      #bottom: row by row
      fluidRow(
        column(12, tags$h3("Explore by ZIP code:"))
      ),
      fluidRow(
        column(
          12,
          tabsetPanel(
            tabPanel(
              "Clients by ZIP Code",
              plotlyOutput("geography_plot_1", height = "300px")
            ),
            tabPanel(
              "Waitlists by ZIP Code",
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
          tags$p("Public data was sourced from North Carolina Data Portal's ",
                 tags$a("Community Health Assessment.",
                        href = "https://ncdataportal.org/community-health-needs-assessment/?REPORT=%7B%22name%22%3A%22North%20Carolina%20Data%20Portal%20Report%22%2C%22style%22%3A%22nc%22%7D",
                        target = "_blank",
                        rel = "noopener noreferrer"))
        )
      )
    ),
    
    ## Tab 2: MOBILITY----
    nav_panel(
      "Mobility",
      tags$h2("Mobility Through the System"),
      fluidRow(
        column(
          6,
          plotlyOutput("mean_time_on_waitlist_plot", height = "450px"),
          radioButtons( 
            inputId = "mean_time_input",
            label = NULL,
            choices = list(
              "Overall" = "Overall",
              "Race" = "race_simple.x", 
              "Gender" = "gender",
              "Age" = "age_group", 
              "Veteran" = "is_veteran", 
              "Zipcode" = "zipcode"
            ),
            selected = "Overall",
            inline = TRUE
          )
        ), 
        column(
          6, 
          plotlyOutput("pathways_through_waitlist_plot", height = "450px"),
          radioButtons( 
            inputId = "pathway_input",
            label = NULL,
            choices = list(
              "Overall" = "Overall",
              "Race" = "race_simple.x", 
              "Age" = "age_group",
              "Zipcode" = "zipcode"
            ),
            selected = "Overall",
            inline = TRUE
          )
        )
      ), 
      fluidRow(
        column(12, tags$h3("Individual Journeys")), 
        column(12, 
               tabsetPanel(
                 id = "journey_tabs",
                 tabPanel("Person 1", 
                          plotlyOutput("person_1_journey_plot", height = "450px")
                 ),
                 tabPanel("Person 2", 
                          plotlyOutput("person_2_journey_plot", height = "450px")
                 ),
                 tabPanel("Person 3", 
                          plotlyOutput("person_3_journey_plot", height = "450px")
                 ),
                 tabPanel("Person 4", 
                          plotlyOutput("person_4_journey_plot", height = "450px")
                 )
               )
        )
      )
    ),
    ## Tab 3: NUMBERS OF CLIENTS & DEMOGRAPHICS SERVED----
    
    nav_panel(
      "Clients & Demographics",
      tags$h2("Who We Serve"),
      
      tabsetPanel(
        id = "clients_tabs",
        tabPanel(
          "Numbers of Clients",
          
          tabsetPanel(
            id = "numbers_tabs",
            tabPanel(
              "People Served",
              plotlyOutput("margaret_people", height = "520px")
            ),
            
            tabPanel(
              "Support Types",
              plotlyOutput("margaret_support", height = "520px")
            ),
            
            tabPanel(
              "Funding Categories",
              plotlyOutput("margaret_funding", height = "520px")
            )
          )
        ),
        
        tabPanel(
          "Demographics Served",
          
          tabsetPanel(
            id = "demo_tabs",
            tabPanel(
              "Age",
              plotlyOutput("margaret_age", height = "520px")
            ),
            
            tabPanel(
              "Race/Ethnicity",
              plotlyOutput("margaret_race", height = "520px")
            ),
            
            tabPanel(
              "Veteran Status",
              plotlyOutput("margaret_veteran", height = "520px"),
              tags$p("Note: veteran status information was not available for waitlist enrollees so client/waitlist comparisons cannot be made.")
            )
          )
        )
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
        column(12, plotly::plotlyOutput("funding_plot", height = "450px", width = "100%"))
      ),
      tags$h3("Selected Funding Type"),
      plotly::plotlyOutput("funding_detail_plot", height = "300px")
    ),
    ##Tab 5: FINAL RECOMMENDATIONS ----
    nav_panel(
      "Recommendations",
      tags$h2("Final Suggestions"),
      
      tags$details(
        tags$summary("Prioritize enrolling waitlist clients based on background, not just time on the waitlist"),
        tags$p("Enrollment currently occurs on a first-come, first-served basis. While this system guarantees some waitlisted people are not waiting for significantly longer times than their peers, it doesn't allow MOW Durham to meet local malnutrition needs most effectively. As it is, many waitlist enrollees currently spend over a year on average waiting to be enrolled in the fully paid hot lunch service. That year of waiting is not uniform in impact to all: it can place vastly different amounts of stress on different people depending on their circumstances and support systems."),
        tags$p("MOW Durham serves a wide range of ages, but the breakdown between clients and waitlisted folks varies. Just 10% of its clients are under the ‘age of 60 (around 200 people) compared to 17% of its waitlist enrollees (over 300 people) over the last 4 years. Refer to ",
               actionLink("go_age", "Who We Serve > Demographics Served > Age"),
               ". The same plot shows that the number of waitlisted individuals in the 75-84 and 85+ age ranges, meanwhile, have historically lagged behind the number of clients in those ranges over the 2022-2026 timeframe. Ideally to make the comparison more meaningful we’d compare these numbers to the base numbers of each age range in Durham County, but detailed population data on age is not available. Therefore, at a glance, the data suggests—without making causal inferences—that MOW is serving more people from these vulnerable older populations than are currently on the waiting list. We conclude that MOW’s efforts are particularly impactful for older generations, for whom having steady nutrition most directly mitigates their risks for health complications, fragility, and need for emergency care."),
        tags$p("It seems advisable that prioritizing the enrollment of older people on the waitlist (in the 75+ age range of interest) could help MOW Durham fulfill an already-shrinking need for nutrition even faster. At the same time, MOW Durham might also want to prioritize the especially young people on their roster. Given there seems to be the growing need from the under-65 population, as evidenced by the larger number of those waitlisted than of those being served, serving these younger clients who cannot yet access Social Security support could proactively fulfill malnutrition needs. Perhaps with some earlier-stage food assistance, younger individuals in need could reach a more stable food situation before they develop the higher health risks and urgency of need that older individuals face. Younger individuals also might need the MOW program for a shorter duration and voluntarily leave upon achieving stability, freeing up resources for MOW Durham to enroll further clients."),
        tags$p("Another vulnerable population to prioritize enrolling are veterans and their families. Durham is home to a Veterans Affairs Medical Center, one of less than ten full-fledged centers in North Carolina (not counting the several clinics the VA also operates in the state). It’s likely that some veterans and their families move to Durham in no small part due to easier access to healthcare through the center. We lack data on how many veterans apply to the Meals on Wheels waitlist, but status is recorded for enrolled clients: per ",
               actionLink("go_veteran", "this graph"),
               ", Meals on Wheels has served 216 veteran clients from 2022-2026, along with 37 veteran spouses. The veteran population in Durham probably has a significantly larger than average need for MOW services: veterans with service-related medical issues could be made even more vulnerable to food insecurity, and thus need MOW services, if those same medical issues make it difficult to procure their own meals. There are many veterans who live in Durham or moved to be nearer the medical center, and MOW Durham could have an outsize positive impact by prioritizing this group and fast-tracking veteran applications for its programs. At the time of analysis, data on veteran status was only available for clients, not waitlisted individuals. This recommendation is contingent on MOW Durham being able to collect veteran status information and distinguish by it right when a person applies for the waitlist, not just when they eventually enroll.")
      ),
      tags$details(
        tags$summary("Create more 'middle-term' funding and pantry programs"),
        tags$p("The journeys graphs in the Mobility tab (",
               actionLink("go_journey1", "Individual client journey graphs"),
               ") illustrate a few different experiences MOW Durham clients may have in funding their enrollment in the program. Overwhelmingly, clients receiving Meals on Wheels services have more than one source of funding. The Durham Department of Social Services (DSS) funds the program for clients receiving hot lunch (and additionally or alternatively weekend deliveries), but the waitlist to access the fully funded program is lengthy and not all individuals in need are eligible. Therefore it’s typical for some clients to find other sources for funding to receive any type of Meals on Wheels service, often alternating between several rather than finding one stable source of income. Many start with a food pantry assistance program, like a supply of Ensure (nutritional shakes) or donated goods, before working up to enrolling in longer-term funding sources. Those funding sources include private pay and DSS grants, which provide more stability and consistency, but even then some of the featured clients continued using supplemental programs. This demonstrates that support is multifaceted, and there’s a clear distinction between shorter supplementary programs and fuller, more sustained support. Given that clients often move between funding sources or stack funding sources together to procure food, we suggest creating more intermediary programs to bridge the temporary with the long-term. These could last about six months to a year, since the average time someone spends on the waitlist is about a year, to provide some sustained relief until someone is able to enroll onto a DSS-supported or self-paid, sustainable funding program.")
      ),
      tags$details(
        tags$summary("Assess MOW Durham's impact beyond the tangible services it provides"),
        tags$p("Meals on Wheels has twofold impact: through outputs and outcomes. Outputs are the tangible, quantifiable services MOW Durham provides; for instance, the 871 clients served in fiscal year 2026 as shown in ",
               actionLink("go_people_served", "this plot"),
               ". Outcomes are longer term and capture the second-order effects that MOW cannot directly measure but nevertheless contributes to. Every person that Meals on Wheels serves improves their nutrition and health, a benefit that can ripple outward to other areas of life: greater health can mitigate future adverse or emergency health events, enable more employment, and empower more mobility and community engagement. All these positive benefits together reduce the demand placed on other welfare and support programs, freeing up more resources to serve more people. We can see ",
               actionLink("go_geography", "in the Geography maps"),
               "that the scope of MOW Durham’s services extend beyond just Durham county; some ZIP codes with enrolled clients border on other counties with other MOW chapters. Durham County and its surrounding area has elevated levels of need, no doubt given its location in the population-dense Research Triangle area: it has greater numbers of SNAP-ineligible food insecure residents (a growing population given recent federal legislation’s restrictions on SNAP benefits) and elderly 65+-aged residents, in Durham and Wake counties in particular. These areas have greater need, and that only makes MOW Durham’s work more compelling. When Meals on Wheels programs address malnutrition, they create positive outcomes that reduce the already-high demand on local social support programs. We can’t know the counterfactual of how great need would be without MOW’s activity, but need would likely be greater. In a more vulnerable population, MOW Durham’s impact is more amplified, compelling, and crucial. It plays an important role in directly meeting needs of the food-insecure elderly in Durham. Thus we should recognize and support MOW Durham’s work for not only directly providing food but also significantly improving community welfare through all of the avenues that malnutrition touches.")
      ),
      
      tags$p(""),
      
      tags$h4("Suggested extensions"), #need some kind of line break before this
      tags$ul(
        tags$li("Continue updating the data with subsequent fiscal years. Every statistic computed and recommendation discussed here is based on the 2022-2026 timeframe of data available to observe. Lengthening this timeframe into the future by adding more years of data could reveal trends previously unseen and/or corroborate the trends seen here."),
        tags$li("In a similar vein, set up an API call to live-update the health metrics data from the NC Data Portal so that these numbers remain relevant in future years.")
      )
    ),
    
    ##Tab 6: ABOUT----
    nav_panel(
      "About/References",
      tags$h2("About the Creators and References"),
      includeMarkdown("about.md")
    ),
    
    tags$footer(
      class = "mow-footer",
      "Made in December 2026 by a team of Duke undergraduates in the Statistical Science Majors Union (SSMU)."
    )
  )
)
# Server------

server <- function(input, output, session) {
  
  observeEvent(input$go_geography, {
    nav_select("main_nav", "Geography")
  })
  
  observeEvent(input$go_funding, {
    nav_select("main_nav", "Funding Sources")
  })
  
  observeEvent(input$go_mobility, {
    nav_select("main_nav", "Mobility")
  })
  
  observeEvent(input$go_race, {
    nav_select("main_nav", "Clients & Demographics")
    nav_select("clients_tabs", "Demographics Served")
    nav_select("demo_tabs", "Race/Ethnicity")
  })
  
  observeEvent(input$go_age, {
    nav_select("main_nav", "Clients & Demographics")
    nav_select("clients_tabs", "Demographics Served")
    nav_select("demo_tabs", "Age")
  })
  
  observeEvent(input$go_veteran, {
    nav_select("main_nav", "Clients & Demographics")
    nav_select("clients_tabs", "Demographics Served")
    nav_select("demo_tabs", "Veteran Status")
  })
  
  observeEvent(input$go_journey1, {
    nav_select("main_nav", "Mobility")
    nav_select("journey_tabs", "Person 1")
  })
  
  observeEvent(input$go_people_served, {
    nav_select("main_nav", "Clients & Demographics")
    nav_select("clients_tabs", "Numbers of Clients")
    nav_select("numbers_tabs", "People Served")
  })

  ## Geography----------------
  
  nc_outline <- st_union(nc_counties) #for the inset plot
  
  zip_map_data <- reactive({
    validate(need(input$map_color_layer != "Length of time waiting",
                  "Average time on the waitlist is not built yet."))
    
    fy_start <- as.Date(paste0(input$map_fy[1] - 1, "-07-01"))
    fy_end   <- as.Date(paste0(input$map_fy[2], "-06-30"))
    
    people <- map_people |>
      filter(group == input$map_group,
             !is.na(start), start <= fy_end, is.na(end) | end >= fy_start)
    if (input$map_race != "All") {
      people <- filter(people, race_simple == input$map_race)
    }
    if (input$map_group == "Clients" && input$map_program_type != "All") {
      people <- filter(people, meal == input$map_program_type)
    }
    
    zcta_counts <- people |> summarise(n = n_distinct(id), .by = zip)
    
    d <- nc_zctas |>
      left_join(zcta_counts, by = c("geoid20" = "zip")) |>
      mutate(n = replace_na(n, 0))
    
    validate(need(any(d$n > 0), "No one matches these filters."))
    
    d |>
      st_filter(st_as_sfc(st_bbox(filter(d, n > 0)))) |>
      mutate(#n_shown = n, 
             n_shown = if_else(n == 0, NA_real_, as.numeric(n)),
             #n_shown = suppress_small(n), ! to avoid re-identification could drop ZCTAs with <10
             value = if (input$map_color_layer == "Absolute counts") {
               n_shown
             } else {
               if_else(pop_2020_census > 0, n_shown / pop_2020_census * 100, NA_real_)
             })
  })
  
  # jagged outer boundary of the ZCTAs currently shown on the MOW map
  zip_outline <- reactive({
    tryCatch({
      g <- zip_map_data() |> st_geometry() |> st_make_valid() |> st_union()
      st_sf(geometry = st_transform(g, st_crs(nc_demo_by_county)))
    }, error = function(e) NULL)   # e.g. "Length of time waiting" or no matches -> no outline
  })
  
  output$map_mow_clients <- renderPlotly({
    d <- zip_map_data()
    is_pct <- input$map_color_layer == "% of population"
    legend <- paste0(
      if (input$map_group == "Clients") "Clients served" else "People on waitlist",
      if (is_pct) " (% of ZCTA population)" else ""
    )
    fy_label <- if (input$map_fy[1] == input$map_fy[2]) {
      paste0("FY", input$map_fy[1])
    } else {
      paste0("FY", input$map_fy[1], "-", input$map_fy[2])
    }
    fmt <- if (is_pct) label_number(accuracy = 0.01, suffix = "%") else label_comma()
    
    d <- d |>
      mutate(tip = paste0("ZCTA: ", geoid20, "<br>", legend, ": ",
                          ifelse(is.na(value), "fewer than 10 (suppressed)", fmt(value))))
    
    p <- ggplot(d) +
      geom_sf(aes(fill = value, text = tip), color = "white", linewidth = 0.1) +
      scale_fill_gradient(low = mow_colors[["primary"]],
                          high = mow_colors[["info"]],
                          na.value = "grey88",
                          name = str_wrap(legend, 18),
                          labels = fmt) +
      labs(title = paste0(legend, ", ", fy_label)) +
      theme_void() +
      theme(plot.title = element_text(color = mow_colors[["info"]], face = "bold"),
            legend.title = element_text(color = mow_colors[["info"]]),
            legend.text = element_text(color = mow_colors[["info"]]))
    
    ggplotly(p, tooltip = "text")
  })
  
  #! note to self: make this plot less zoomed in / fix whitespace
  output$map_pop_stat <- renderPlotly({
    stat <- input$pop_stat
    legend <- names(health_options)[health_options == stat]
    
    # % of county population only makes sense for headcount stats, not the total itself
    # or the people-per-clinician ratio
    is_count_stat <- !stat %in% c("total_population",
                                  "ratio_of_population_to_primary_care_clinicians_2025")
    
    d <- nc_demo_by_county |>
      mutate(value = .data[[stat]],
             pct_of_pop = value / total_population * 100,
             tip = if (is_count_stat) {
               paste0(name, " County<br>",
                      legend, ": ", comma(value),
                      "<br>% of total county population: ", round(pct_of_pop, 1), "%")
             } else {
               paste0(name, " County<br>", legend, ": ", comma(value))
             })
    
    p <- ggplot(d) +
      geom_sf(aes(fill = value, text = tip), color = "white", linewidth = 0.15) +
      scale_fill_gradient(low = mow_colors[["warning"]],
                          high = mow_colors[["danger"]],
                          na.value = "grey88",
                          name = str_wrap(legend, 18),
                          labels = label_comma()) +
      labs(title = legend) +
      theme_void() +
      theme(plot.title = element_text(color = mow_colors[["info"]], face = "bold"),
            legend.title = element_text(color = mow_colors[["info"]]),
            legend.text = element_text(color = mow_colors[["info"]]))
    
    outline <- zip_outline()
    if (!is.null(outline)) {
      p <- p +
        geom_sf(data = outline, inherit.aes = FALSE, fill = NA,
                color = mow_colors[["info"]], linewidth = 0.8) +
        labs(caption = "Dark outline = area shown on the MOW map")
    }
    
    ggplotly(p, tooltip = "text")
  })
  
  #extra/if time: summary stats and plots for funsies
  
  output$geography_plot_1 <- renderPlotly({
    p <- clients_geo |>
      filter(year(service_start_date) <= input$map_fy[2] &
               year(service_start_date) >= input$map_fy[1]) |>
      summarize(zip = as.character(min(zip)), .by = client_id) |>
      mutate(zip = replace_na(zip, "Missing")) |>
      count(zip) |>
      mutate(zip = fct_reorder(zip, n),
             text = paste("Clients:", n)) |>
      ggplot(aes(x = n, y = zip, fill = zip == "Missing", text = text)) +
      geom_col() +
      scale_fill_manual(values = c("TRUE" = mow_colors[["info"]],
                                   "FALSE" = mow_colors[["secondary"]])) +
      labs(x = "Number of Clients Served",
           y = "ZIP Code",
           title = str_glue("ZIP codes most frequently served",
                               "{start}-{end}",
                               start = input$map_fy[1],
                               end = input$map_fy[2])) +
      theme_bw() +
      theme(legend.position = "none")
    
    ggplotly(p, tooltip = "text") |> layout(showlegend = FALSE)
  })
  
  output$geography_plot_2 <- renderPlotly({
    p <- waitlist_geo |>
      mutate(fy = year(fy)) |>
      filter(fy >= input$map_fy[1] & fy <= input$map_fy[2]) |>
      summarize(zip = as.character(min(zipcode)), .by = waitlist_id) |>
      mutate(zip = replace_na(zip, "Missing")) |>
      count(zip) |>
      mutate(zip = fct_reorder(zip, n),
             text = paste("Waitlisted People:", n)) |>
      ggplot(aes(x = n, y = zip, fill = (zip == "Missing"), text = text)) +
      geom_col() +
      scale_fill_manual(values = c("TRUE" = "gray",
                                   "FALSE" = mow_colors[["danger"]])) +
      labs(x = "Number of People on the Waitlist",
           y = "ZIP Code",
           title = str_glue("ZIP codes with most people on the waitlist",
                            "{start}-{end}",
                            start = input$map_fy[1],
                            end = input$map_fy[2])) +
      theme_bw() +
      theme(legend.position = "none")
    
    ggplotly(p, tooltip = "text") |> layout(showlegend = FALSE)
  })
  
  output$geography_stat_table <- renderDT(
    data.frame(metric = "PLACEHOLDER", value = NA),
    rownames = FALSE,
    options = list(dom = "t") #hides the search box/paging for small tables
  )
  
  ##Mobility----------------
  
  output$mean_time_on_waitlist_plot <- renderPlotly({
    plot_data <- aven_waitlist
    
    if (input$mean_time_input == "Overall") {
      p <- aven_waitlist |>
        ggplot(aes(x = months_on_waitlist)) +
        geom_histogram(binwidth = 1,
                       fill = mow_colors[["info"]]) +
        coord_cartesian(xlim = c(0, 24)) +
        labs(
          title = "Overall Time Spent on Waitlist",
          x = "Months", y = "Number of clients",
          caption = "Waitlisted clients from 2022 - 2026 who eventually became clients"
        ) +
        theme_bw()
      return(ggplotly(p))
    }
    
    if (input$mean_time_input == "race_simple.x") {
      plot_data <- plot_data |> filter(!is.na(race_simple.x))
    }
    
    if (input$mean_time_input == "zipcode") {
      plot_data <- plot_data |>
        filter(!zipcode %in% c(20877, 26705, 27113, 27278, 27503, 27572, 27573, 28433))
    }
    
    if (input$mean_time_input == "age_group") {
      plot_data <- plot_data |> filter(age_group != "Unknown")
    }
    
    p <- plot_data |>
      filter(!is.na(.data[[input$mean_time_input]])) |>
      group_by(category = as.character(.data[[input$mean_time_input]])) |>
      summarize(mean_months = mean(months_on_waitlist, na.rm = TRUE)) |>
      ggplot(aes(x = fct_reorder(category, mean_months, .desc = TRUE),
                 y = mean_months)) +
      geom_col(width = 0.7,
               fill = mow_colors[["warning"]]) +
      scale_x_discrete(labels = scales::label_wrap(6)) +
      theme_bw() +
      labs(
        title = "Mean Time Spent on Waitlist",
        x = NULL,
        y = "Mean Months",
        caption = "Waitlisted clients from 2022 - 2026, who eventually became clients"
      )
    
    ggplotly(p)
  })
  
  output$pathways_through_waitlist_plot <- renderPlotly({
    pathways_data <- aven_across_data
    
    if (input$pathway_input == "Overall") {
      pathway_plot <- pathways_data |> 
        count(path) |>
        mutate(prop = n/sum(n)) |>
        ggplot(aes(x = path, y = prop)) +
        geom_col(width = 0.7,
                 fill = mow_colors[["secondary"]]) +
        scale_x_discrete(labels = scales::label_wrap(6)) +
        theme_bw() +
        labs(
          title = "Pathways Through the Waitlist",
          x = "Time Spent", y = "Proportion of waitlist",
          caption = "Waitlisted clients from 2022 - 2026"
        )
      return(ggplotly(pathway_plot))
    }
    
    if (input$pathway_input == "race_simple.x"){
      pathways_data <- aven_across_data |>
        mutate(race_simple.x = case_when(
          race_clean == "Unknown/Missing" ~ "Unknown", 
          .default = race_clean)
        )
    }
    if (input$pathway_input == "zipcode") {
      pathways_data <- aven_across_data |>
        filter(!zipcode %in% c(20877, 26705, 27113, 27278, 27503, 27572, 27573, 28433, 27717, "Bahama", "Durham", 27560, 27702, 27708, 27710, 27717)) |>
        filter(!is.na(zipcode))
    }
    
    pathway_plot <- pathways_data |>
      count(.data[[input$pathway_input]], path) |>
      group_by(.data[[input$pathway_input]]) |>
      mutate(prop = n/sum(n)) |>
      ungroup() |>
      ggplot(aes(x = .data[[input$pathway_input]], y = prop, fill = path)) +
      geom_col(width = 0.7) +
      scale_x_discrete(labels = scales::label_wrap(6)) +
      theme_bw() +
      theme(
        legend.key.size   = unit(0.4, "cm"),
        legend.text       = element_text(size = 8),
        legend.title      = element_text(size = 9),
        axis.text.x       = element_text(size = 8)
      ) +
      scale_fill_manual(values = c(
        "Less than a year"                  = "darkgrey",
        "1 year"                            = "#14374F",
        "2 years"                           = "#52B5C2",
        "3 years"                           = "lightblue",
        "4 years"                           = "#AC3F7A",
        "Left & then rejoined"              = "#E7C948",
        "Left waitlist without being served" = "#B2CF53"
      )) +
      labs(
        title = "Pathways Through the Waitlist",
        x = NULL, y = "Proportion of pathway",
        caption = "Waitlisted clients from 2022 - 2026; includes those who did not become clients"
      )
    ggplotly(pathway_plot) |>
      layout(
        legend = list(
          orientation = "h",
          x = 0.5, xanchor = "center",
          y = -0.3, yanchor = "top"
        ),
        margin = list(b = 120)
      )
  })
  
  output$person_1_journey_plot <- renderPlotly({
    person_1_plot <- clients |>
      filter(client_id == 3378) |>
      ggplot(aes(x = funding, ymin = service_start_date, ymax = service_end_date)) +
      geom_linerange(linewidth = 8, color = "#52B5C2") +
      coord_flip() +
      scale_y_date(date_breaks = "3 months", date_labels = "%b %Y") +
      theme_bw() +
      labs(x = "Funding type", y = "Date")
   
   ggplotly(person_1_plot) |>
     layout(
     margin = list(l = 120),
     yaxis = list(
       title = list(text = "Funding type", standoff = 25),
       automargin = TRUE
     )
   )
  })
  
  output$person_2_journey_plot <- renderPlotly({
    person_2_plot <- clients |>
      filter(client_id == 3970) |>
      ggplot(aes(x = funding, ymin = service_start_date, ymax = service_end_date)) +
      geom_linerange(linewidth = 8, color = "#52B5C2") +
      coord_flip() +
      scale_y_date(date_breaks = "1 year", date_labels = "%b %Y") +
      theme_bw() +
      labs(x = "Funding type", y = "Date")
    
    ggplotly(person_2_plot) |>
      layout(
        margin = list(l = 120),
        yaxis = list(
          title = list(text = "Funding type", standoff = 25),
          automargin = TRUE
        )
      )
  })
  
  output$person_3_journey_plot <- renderPlotly({
    person_3_plot <- clients |> 
      filter(client_id == 4226) |>
      ggplot(aes(x = funding, ymin = service_start_date, ymax = service_end_date)) +
      geom_linerange(linewidth = 8, color = "#52B5C2") +
      coord_flip() +
      scale_y_date(date_breaks = "1 year", date_labels = "%b %Y") +
      theme_bw() +
      labs(x = "Funding type", y = "Date")
    
    ggplotly(person_3_plot)  |>
      layout(
        margin = list(l = 120),
        yaxis = list(
          title = list(text = "Funding type", standoff = 25),
          automargin = TRUE
        )
      )
  })
  
  output$person_4_journey_plot <- renderPlotly({
    person_4_plot <- clients |>
      filter(client_id == 4666) |>
      ggplot(aes(x = funding, ymin = service_start_date, ymax = service_end_date)) +
      geom_linerange(linewidth = 8, color = "#52B5C2") +
      coord_flip() +
      scale_y_date(date_breaks = "1 year", date_labels = "%b %Y") +
      theme_bw() +
      labs(x = "Funding type", y = "Date")
    
    ggplotly(person_4_plot)  |>
      layout(
        margin = list(l = 120),
        yaxis = list(
          title = list(text = "Funding type", standoff = 25),
          automargin = TRUE
        )
      )
  })
  
  ## Clients and Demographics ----

  ### Plot 1: People served ----
  output$margaret_people <- renderPlotly({
    ggplotly(
      margaret_people +
        theme_bw() +
        aes(text = paste0(
          "Fiscal Year: ", fy,
          "<br>People Served: ", people
        )),
      tooltip = "text"
    )
  })
  
  ### Plot 2: Support types ----
  output$margaret_support <- renderPlotly({
    ggplotly(
      margaret_support +
        theme_bw() +
        aes(text = paste0(
          "Support Type: ", support_type,
          "<br>Clients: ", people
        )),
      tooltip = "text"
    )
  })
  
  ### Plot 3: Funding categories ----
  output$margaret_funding <- renderPlotly({
    ggplotly(
      margaret_funding +
        theme_bw() +
        aes(text = paste0(
          "Funding Category: ", funding_label,
          "<br>Clients: ", people
        )),
      tooltip = "text"
    )
  })
  
  ### Plot 4: Age ----
  output$margaret_age <- renderPlotly({
    ggplotly(
      margaret_age +
        theme_bw() +
        aes(text = paste0(
          "Population: ", population,
          "<br>Age Group: ", age_group,
          "<br>People: ", people,
          "<br>Percentage: ", scales::percent(share, accuracy = 0.1)
        )),
      tooltip = "text"
    )
  })
  
  ### Plot 5: Race/Ethnicity ---
  output$margaret_race <- renderPlotly({
    ggplotly(
      margaret_race +
        theme_bw() +
        aes(text = paste0(
          "Population: ", population,
          "<br>Recorded Race/Ethnicity: ", race_label,
          "<br>People: ", people,
          "<br>Percentage: ", scales::percent(share, accuracy = 0.1)
        )),
      tooltip = "text"
    )
  })
  
  ### Plot 6: Veteran Status ----
  output$margaret_veteran <- renderPlotly({
    ggplotly(
      margaret_veteran +
        theme_bw() +
        aes(text = paste0(
          ifelse(
            measure == "is_veteran",
            "Veteran Status",
            "Spouse-of-Veteran Status"
          ),
          ": ", status,
          "<br>Clients: ", people
        )),
      tooltip = "text"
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
      funding, funding_category, service_end_reason,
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
      dplyr::count(funding_category, name = "People") |>
      dplyr::rename('Funding Group' = funding_category)
  })
  
  output$funding_chart <- plotly::renderPlotly({
    year <- sub("^FY", "", as.character(input$funding_fy))
    served_col <- paste0("served_", year)
    
    shiny::req(served_col %in% names(funding_df))
    
    chart_data <- funding_df |>
      dplyr::filter(.data[[served_col]]) |>
      dplyr::count(funding_category, funding, name = "records")
    
    p <- ggplot(chart_data, aes(x = funding_category, y = records, fill = funding)) +
      geom_col() +
      labs(x = "Funding Type", y = "Number of Services") +
      theme_bw()
    
    ggplotly(p)
  })
  
  output$funding_plot <- plotly::renderPlotly({
    year <- sub("^FY", "", input$funding_fy)
    served_col <- paste0("served_", year)  # FY26 -> served_26
    
    shiny::req(served_col %in% names(funding_df))
    
    chart_data <- funding_df |>
      dplyr::filter(.data[[served_col]]) |>
      dplyr::count(funding_category, funding, name = "records")
    
    group_order <- chart_data |>
      dplyr::summarise(total = sum(records), .by = funding_category) |>
      dplyr::arrange(dplyr::desc(total)) |>
      dplyr::pull(funding_category)
    
    total_records <- sum(chart_data$records)
    
    plot_data <- chart_data |>
      dplyr::mutate(funding_category = factor(funding_category, levels = group_order)) |>
      dplyr::arrange(funding_category, dplyr::desc(records), funding) |>
      dplyr::mutate(i = dplyr::row_number(),             # segment rank within each funding type
                    column_total = sum(records),
                    .by = funding_category) |>
      dplyr::mutate(
        bar_color = c("#52B5C2", "#B2CF53")[(i - 1) %% 2 + 1],      # alternate colors
        text = paste0(
          "Funding Source: ", funding, " (", records, ") <br>Funding Type: ",
          funding_category, " (", column_total, ")",
          "<br>Funding Type Proportion: ", column_total, "/", total_records,
          " (~", round(column_total / total_records * 100, 2), "%) in ",
          input$funding_fy
        )
      )
    
    p <- ggplot(plot_data,
                aes(x = funding_category, y = records, fill = bar_color,
                    group = i, key = as.character(funding_category), text = text)) +
      geom_col(width = 0.7, position = position_stack(reverse = TRUE)) +
      scale_fill_identity() +
      scale_x_discrete(labels = scales::label_wrap(12)) +
      labs(x = "Funding Type", y = "Number of Records") +
      theme_bw() +
      theme(legend.position = "none")
    
    ggplotly(p, tooltip = "text", source = "funding_main") |>
      plotly::layout(
        hoverlabel = list(
          bgcolor = "#143850",
          font = list(color = "#FFFFFF")
        )
      ) |>
      plotly::event_register("plotly_click")
  })
  
  output$funding_detail_plot <- plotly::renderPlotly({
    click <- plotly::event_data("plotly_click", source = "funding_main")
    shiny::req(click, click$key)
    
    selected_group <- as.character(click$key)
    year <- sub("^FY", "", input$funding_fy)
    served_col <- paste0("served_", year)  # FY26 -> served_26
    
    shiny::req(served_col %in% names(funding_df))
    shiny::req(selected_group %in% funding_df$funding_category)
    
    detail_data <- funding_df |>
      dplyr::filter(.data[[served_col]], funding_category == selected_group) |>
      dplyr::count(funding, name = "records") |>
      dplyr::arrange(dplyr::desc(records)) |>
      dplyr::mutate(
        funding = forcats::fct_reorder(funding, records),   # largest bar on top
        text = paste0(
          "Funding Source: ", funding, " (", records, ")",
          "<br>Proportion: ", records, "/", sum(records), " (~",
          round(records / sum(records) * 100, 2), "%) of ",
          selected_group, " in ", input$funding_fy
        )
      )
    
    p <- ggplot(detail_data, aes(x = records, y = funding, text = text)) +
      geom_col(fill = "#52B5C2") +
      labs(title = paste(selected_group, input$funding_fy),
           x = "Number of Records", y = "Funding") +
      theme_bw()
    
    ggplotly(p, tooltip = "text") |>
      plotly::layout(
        hoverlabel = list(
          bgcolor = "#143850",
          font = list(color = "#FFFFFF")
        )
      )
  })
}

shinyApp(ui = ui, server = server)