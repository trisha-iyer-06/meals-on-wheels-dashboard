#combining
library(shiny)
library(bslib)
library(tidyRSS)
library(tidyverse)
library(janitor)
library(fredr)
library(plotly)
library(shinythemes)
library(readxl)
library(scales)

sector_queries <- list(
  "All" = "US economy sectors",
  "Technology" = "technology sector",
  "Healthcare" = "healthcare sector",
  "Financials" = "financial services sector",
  "Consumer Staples" = "consumer staples sector",
  "Energy" = "energy sector",
  "Industrials" = "industrials sector",
  "Materials" = "basic materials sector",
  "Real Estate" = "real estate sector",
  "Utilities" = "utilities sector"
)

sector_etfs <- list(
  "Technology" = "XLK",
  "Healthcare" = "XLV",
  "Financials" = "XLF",
  "Consumer Staples" = "XLP",
  "Energy" = "XLE",
  "Industrials" = "XLI",
  "Materials" = "XLB",
  "Real Estate" = "XLRE",
  "Utilities" = "XLU"
)


fredr_set_key("c3aeed7e14895e43a1ded08b12b46c28")

htmlFrame <- function(path, height = "800px") {
  content <- paste(readLines(path, warn = FALSE), collapse = "\n")
  tags$iframe(
    srcdoc = content,
    style = paste0("width:100%; height:", height, "; border:none;"),
    sandbox = "allow-same-origin allow-scripts"
  )
}

ui <- fluidPage(
  theme = shinytheme("cerulean"),
  navset_tab(
    nav_panel(
      "title of the tab", 
      tags$h2("title at the top of the page"), # an HTML header, can change to h3 for different size etc.
      fluidRow(
        column(
          4,
          selectInput(
            "overview_period",
            label = "Performance Timeframe",
            choices = c(
              "5 Days" = "5D",
              "1 Month" = "1M",
              "6 Months" = "6M",
              "1 Year" = "1Y"
            ),
            selected = "5D"
          )
        ),
        column(8, htmlOutput("newsFeed"))
      ),
      fluidRow(
        column(6, DT::dataTableOutput("overview_select")),
        column(6, plotlyOutput("overview_select_plot", height = "300px"))
      ),
      fluidRow(
        column(
          9,
          tabsetPanel(
            tabPanel(
              "PCE",
              plotlyOutput("pce_plot", height = "300px"),
              tags$div(
                style = "display: flex; justify-content: center; margin-top: 15px;",
                radioButtons(
                  "pce_type",
                  label = NULL,
                  choices = c("Inflation Rate", "Index Value"),
                  selected = "Inflation Rate",
                  inline = TRUE
                )
              )
            ),
            tabPanel("GDP", plotlyOutput("gdp_plot", height = "300px"))
          )
        ),
        column(
          3,
          tags$h4("Exchange Rates"),
          tags$p("How much $1 USD could buy in each currency"),
          tableOutput("exchangerates"),
          tags$p("Exchange rates are from 1 day ago."),
          tags$p(
            "Sourcing Note: Data on this page is sourced from the Federal Reserve Bank of St. Louis (FRED) and Yahoo Finance"
          )
        )
      )
    ),
    
    nav_panel(
      "Write Up",
      tags$h2("Proposal and Write Up"),
      fluidRow(
        column(
          12,
          tabsetPanel(
            tabPanel("Proposal", htmlFrame("proposal.html")),
            tabPanel("Write Up", htmlFrame("index.html"))
          )
        )
      )
    ),
    nav_panel(
      "About/References",
      tags$h2("About the Creators and References"),
      fluidRow(
        column(
          12,
          tabsetPanel(
            tabPanel("About", htmlFrame("about.html")),
            tabPanel("References", htmlFrame("data/README.html"))
          )
        )
      )
    )
  )
)

server <- function(input, output, session) {
  
  #Define any functions you'll need to use upfront
  ##...
  
  #Access a data frame interactively
  ##helpful for filtering/sorting by a user selection e.g. waitlist/client radio buttons 
  
  sp_df <- reactive({
    data.frame(GSPC) |>
      clean_names() |>
      tibble::rownames_to_column(var = "date") |>
      mutate(date = as.Date(date)) |>
      filter(date >= timeframe_start(input$overview_period)) |> #why we need the reactive element
      rename_with(~ stringr::str_remove(.x, "[a-z]+_")) |>
      mutate(
        label_text = paste0(
          "Date: ",
          date,
          "<br>Closing Price: $",
          round(close, 2)
        )
      ) |>
      mutate(df = "S&P 500", value_type = "stock")
  })
  
  output$about_page <- renderUI({
    # Render qmd and return as HTML
    HTML(knitr::knit_child("about.qmd", quiet = TRUE))
  })
  
  #Access data as dataframes
  ##e.g. clean_df <- read_excel(...) |> cleaning pipeline
  
  #Make a plot you can hover over
  output$pce_plot <- renderPlotly({
    
    #set a default selection
    if (input$pce_type == "Inflation Rate") {
      type_selected <- "rate"
    } else {
      type_selected <- "absolute"
    }
    
    pce_df_plot <- pce_df |> filter(value_type == type_selected)
    
    ggplotly(
      ggplot(
        pce_df_plot,
        aes(
          x = x,
          y = y,
          label = label_text #column in df or can mutate
        )
      ) +
        geom_line(color = "#012169") +
        theme_minimal() +
        labs(...),
      tooltip = c("label")
    ) |>
      style(hovertemplate = paste0(df$label_text, "<extra></extra>"))
  })
  
  output$gdp_plot <- renderPlotly({
    ggplotly(
      ggplot(
        gdp_df,
        aes(
          x = date,
          y = value,
          label = label_text
        )
      ) +
        geom_line(color = "#012169") +
        theme_minimal() +
        labs(...),
      tooltip = c("label")
    ) |>
      style(hovertemplate = paste0(df$label_text, "<extra></extra>"))
  })
  
  #make dataframe of today's overview stats
  
  agg_df <- reactive({
    bind_rows(
      dow_df(),
      sp_df(),
      nasdaq_df(),
      nikkei_df(),
      pce_df |> filter(value_type == "rate"),
      gdp_df
    ) |>
      mutate(value = ifelse(is.na(value), close, value))
  })
  
  agg_df_sum <- reactive({
    agg_df() |>
      drop_na(value) |>
      slice_max(date, by = df) |>
      select(df, date, value) |>
      mutate(value = round(value, 2)) |>
      mutate(
        value = ifelse(
          df == "PCE Inflation",
          paste0(value, "%"),
          paste0("$", value)
        )
      ) |>
      rename(Metric = df, Date = date, `Today's Value` = value)
  })
  
  output$overview_select <- DT::renderDT(
    agg_df_sum(),
    server = TRUE,
    selection = "single"
  )
  
  output$overview_select_plot <- renderPlotly({
    selected <- "Dow"
    
    if (length(input$overview_select_rows_selected) > 0) {
      selected_row <- input$overview_select_rows_selected
      selected <- agg_df_sum()$Metric[selected_row]
    }
    
    if (selected %in% c("GDP", "PCE Inflation")) {
      title_text <- "Current Rate"
    } else {
      title_text <- "Closing Price"
    }
    
    ggplotly(
      ggplot(
        agg_df() |> filter(df == selected),
        aes(
          x = date,
          y = value,
          label = label_text
        )
      ) +
        geom_line(color = "#012169") +
        theme_minimal() +
        labs(
          x = "Date",
          y = title_text,
          title = paste(
            title_text,
            "of",
            selected,
            "Over the Selected Time Period"
          ),
          caption = "Source: St. Louis Federal Reserve Bank & FRED"
        ),
      tooltip = c("label")
    ) |>
      style(hovertemplate = paste0(agg_df()$label_text, "<extra></extra>"))
  })
  
  output$anothertable <- renderTable({
    #make df or call one
    
    #code to make table e.g.
    # df name (to display)
  })
}

shinyApp(ui = ui, server = server)
