#combining
library(shiny)
library(bslib)
library(tidyRSS)
library(tidyverse)
library(janitor)
library(fredr)
library(plotly)
library(quantmod)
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

carouselUI <- function(articles, i, prev_id, next_id) {
  article <- articles[i, ]
  HTML(paste0(
    "<div style='
        margin-top:20px;
        padding:20px;
        border-radius:12px;
        background:#d4d2d2;
        text-align:center;
        font-size:18px;
        min-height:150px;
        display:flex;
        align-items:center;
        justify-content:space-between;
        gap:12px;
      '>
        <button onclick=\"Shiny.setInputValue('",
    prev_id,
    "', Math.random())\"
          style='background:none;border:none;font-size:22px;cursor:pointer;color:#555;padding:0 8px;flex-shrink:0;'>&#8249;</button>
        <div style='flex:1;'>
          <a href='",
    article$item_link,
    "' target='_blank'
             style='text-decoration:none;color:#111;font-weight:600;line-height:1.5;'>",
    article$item_title,
    "</a>
          <p style='margin-top:10px;font-size:13px;color:#888;margin-bottom:0;'>",
    i,
    " of ",
    nrow(articles),
    "</p>
        </div>
        <button onclick=\"Shiny.setInputValue('",
    next_id,
    "', Math.random())\"
          style='background:none;border:none;font-size:22px;cursor:pointer;color:#555;padding:0 8px;flex-shrink:0;'>&#8250;</button>
      </div>"
  ))
}

ui <- fluidPage(
  theme = shinytheme("cerulean"),
  navset_tab(
    nav_panel(
      "US Economy Overview",
      tags$h2("An Overview of the US Economy"),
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
      "Sector Overview",
      tags$h2("Sector Overview"),
      tags$p(
        class = "text-muted",
        "The information on this page reflects sector classifications made by Yahoo Finance, and performance is measured using the corresponding State Street ETFs. The number and types of holdings within each ETF is subject to change, and is dependent on the S&P 500."
      ),
      
      # Main Selection Row
      fluidRow(
        column(
          4,
          selectInput(
            "sector_choice",
            label = "Choose a Sector",
            choices = c("All", names(sector_etfs)),
            selected = "All"
          )
        )
      ),
      
      # Dynamic Content Row
      fluidRow(
        # All sectors
        conditionalPanel(
          condition = "input.sector_choice === 'All'",
          
          column(
            4,
            tags$h3("Day Returns"),
            tableOutput("sector_all_table"),
            tags$p(tags$em("*Price changes reflect a 1 day period"))
          ),
          
          column(
            8,
            tags$h3("All Sector Performance"),
            plotOutput("sector_diverging_plot", height = "150px"),
            tags$div(
              style = "display: flex; justify-content: center; margin-top: 15px;",
              radioButtons(
                "all_period",
                label = NULL,
                choices = c("5D", "1M", "6M", "1Y", "5Y"),
                selected = "5D",
                inline = TRUE
              )
            ),
            tags$div(
              tags$h3("All Sector News"),
              htmlOutput("allSectorFeed")
            )
          )
        ),
        
        # Individual Sector
        conditionalPanel(
          condition = "input.sector_choice !== 'All'",
          column(
            9,
            plotlyOutput("sector_plot", height = "600px"),
            tags$div(
              style = "display: flex; justify-content: center; margin-top: 15px;",
              radioButtons(
                "individual_period",
                label = NULL,
                choices = c("5D", "1M", "6M", "1Y", "5Y"),
                selected = "1Y",
                inline = TRUE
              )
            )
          ),
          column(
            3,
            tags$h3("Sector Summary"),
            tableOutput("sector_summary"),
            tags$hr(),
            uiOutput("dynamic_sector_header"),
            htmlOutput("sectorFeed")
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
  fetchArticles <- function(query) {
    encoded <- utils::URLencode(query, reserved = TRUE)
    url <- paste0(
      "https://news.google.com/rss/search?q=",
      encoded,
      "&hl=en-US&gl=US&ceid=US:en"
    )
    tryCatch(
      tidyfeed(url) |> select(item_title, item_link),
      error = function(e) {
        data.frame(item_title = "Failed to load headlines", item_link = "#")
      }
    )
  }
  
  economyArticles <- reactive({
    fetchArticles("US economy")
  })
  
  econIndex <- reactiveVal(1)
  
  econTimer <- reactiveTimer(6000)
  observeEvent(econTimer(), {
    n <- nrow(economyArticles())
    econIndex(ifelse(econIndex() >= n, 1, econIndex() + 1))
  })
  observeEvent(input$econ_next, {
    n <- nrow(economyArticles())
    econIndex(ifelse(econIndex() >= n, 1, econIndex() + 1))
  })
  observeEvent(input$econ_prev, {
    n <- nrow(economyArticles())
    econIndex(ifelse(econIndex() <= 1, n, econIndex() - 1))
  })
  
  output$newsFeed <- renderUI({
    articles <- economyArticles()
    req(nrow(articles) > 0)
    carouselUI(articles, econIndex(), "econ_prev", "econ_next")
  })
  
  output$dynamic_sector_header <- renderUI({
    req(input$sector_choice)
    tags$h3(paste(input$sector_choice, "News"))
  })
  
  quantmod::getSymbols(c("DOW", "^GSPC", "^IXIC", "^N225"), src = "yahoo")
  
  timeframe_start <- function(period) {
    switch(
      period,
      "5D" = Sys.Date() - days(7),
      "1M" = Sys.Date() - months(1),
      "6M" = Sys.Date() - months(6),
      "1Y" = Sys.Date() - years(1),
      "5Y" = Sys.Date() - years(5)
    )
  }
  
  dow_df <- reactive({
    data.frame(DOW) |>
      clean_names() |>
      tibble::rownames_to_column(var = "date") |>
      mutate(
        date = as.Date(date)
      ) |>
      filter(date >= timeframe_start(input$overview_period)) |>
      rename_with(~ stringr::str_remove(.x, "[a-z]+_")) |>
      mutate(
        label_text = paste0(
          "Date: ",
          date,
          "<br>Closing Price: $",
          round(close, 2)
        )
      ) |>
      mutate(df = "Dow", value_type = "stock")
  })
  
  sp_df <- reactive({
    data.frame(GSPC) |>
      clean_names() |>
      tibble::rownames_to_column(var = "date") |>
      mutate(date = as.Date(date)) |>
      filter(date >= timeframe_start(input$overview_period)) |>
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
  
  nasdaq_df <- reactive({
    data.frame(IXIC) |>
      clean_names() |>
      tibble::rownames_to_column(var = "date") |>
      mutate(date = as.Date(date)) |>
      filter(date >= timeframe_start(input$overview_period)) |>
      rename_with(~ stringr::str_remove(.x, "[a-z]+_")) |>
      mutate(
        label_text = paste0(
          "Date: ",
          date,
          "<br>Closing Price: $",
          close
        )
      ) |>
      mutate(df = "NASDAQ", value_type = "stock")
  })
  
  nikkei_df <- reactive({
    data.frame(N225) |>
      clean_names() |>
      tibble::rownames_to_column(var = "date") |>
      mutate(date = as.Date(date)) |>
      filter(date >= timeframe_start(input$overview_period)) |>
      rename_with(~ stringr::str_remove(.x, "[a-zA-Z0-9_]*_")) |>
      mutate(
        label_text = paste0(
          "Date: ",
          date,
          "<br>Closing Price: $",
          close
        )
      ) |>
      mutate(df = "NIKKEI", value_type = "stock") #need to fix if possible w/more robust pattern
  })
  
  pce_df <- data.frame(fredr(
    series_id = "PCEPI",
    observation_start = Sys.Date() - years(5), #last 5 years of data
    observation_end = Sys.Date()
  )) |>
    clean_names() |>
    select(-c(realtime_start, realtime_end)) |>
    mutate(df = "PCE Inflation") #base year 2017
  
  gdp_df <- data.frame(
    fredr(
      series_id = "GDPC1",
      observation_start = Sys.Date() - years(5), #last 5 years of data
      observation_end = Sys.Date()
    )
  ) |>
    clean_names() |>
    select(-c(realtime_start, realtime_end)) |>
    mutate(
      label_text = paste0(
        "Date: ",
        date,
        "<br>Real GDP Value: ",
        round(value, 2)
      )
    ) |>
    mutate(df = "GDP", value_type = "absolute")
  
  #if API issue recurs, comment out the 2 pipelines above and uncomment these lines
  
  #pce_df <- read_csv("data/pce-df-apr20.csv") clean_names() |>
  #  select(-c(realtime_start, realtime_end)) |>
  #  mutate(
  #    label_text = paste0(
  #      "Date: ",
  #      date,
  #      "<br>Inflation Index: ",
  #      round(value, 2)
  #    )
  #  ) |>
  #  mutate(df = "PCE Inflation") #base year 2017
  #gdp_df <- read_csv("data/gdp-df-apr20.csv") clean_names() |>
  #select(-c(realtime_start, realtime_end)) |>
  # mutate(
  #   label_text = paste0(
  #     "Date: ",
  #     date,
  #     "<br>Real GDP Value: ",
  #     round(value, 2)
  #   )
  # ) |>
  # mutate(df = "GDP", value_type = "absolute")
  
  pce_atl <- read_excel(
    path = "data/GDPTrackingModelDataAndForecasts.xlsx",
    sheet = "Consumption",
    range = "H3:FV6"
  ) |>
    clean_names() |>
    rowid_to_column(var = "rowid") |>
    filter(rowid == 3) |>
    pivot_longer(
      cols = -rowid,
      names_to = "date",
      values_to = "rate"
    ) |>
    mutate(date = as.numeric(str_remove(date, "x"))) |>
    mutate(date = as.Date(date)) |>
    select(-rowid) |>
    drop_na(rate) |>
    mutate(
      date = date - years(70) - month(3),
      quarter2 = paste(month(date), year(date), sep = "-")
    )
  
  write_csv(pce_atl, "data/pce-atl-clean.csv")
  
  pce_df <- pce_df |>
    mutate(
      quarter1 = paste(month(date), year(date), sep = "-")
    ) |>
    inner_join(pce_atl, by = join_by(quarter1 == quarter2)) |>
    select(-c(quarter1, date.y)) |>
    rename(absolute = value, date = date.x) |>
    pivot_longer(
      c(absolute, rate),
      names_to = "value_type",
      values_to = "value"
    ) |>
    mutate(
      label_text = paste0(
        "Date: ",
        date,
        "<br>Value: ",
        round(value, 2)
      )
    )
  
  output$pce_plot <- renderPlotly({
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
          x = date,
          y = value,
          label = label_text
        )
      ) +
        geom_line(color = "#012169") +
        theme_minimal() +
        labs(
          x = "Date",
          y = ifelse(
            type_selected == "rate",
            "% Quarterly Inflation Rate",
            "Index (2017 = 100)"
          ),
          title = "Personal Consumption Expenditure (PCE) - Inflation Measurement",
          subtitle = "Past 5 years",
          caption = "Source: St. Louis Federal Reserve Bank & FRED"
        ),
      tooltip = c("label")
    ) |>
      style(hovertemplate = paste0(pce_df_plot$label_text, "<extra></extra>"))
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
        labs(
          x = "Date",
          y = "Billions of Chained 2017 Dollars",
          title = "Real Gross Domestic Product (GDP)",
          #subtitle = "2020-present",
          caption = "Source: St. Louis Federal Reserve Bank & FRED"
        ),
      tooltip = c("label")
    ) |>
      style(hovertemplate = paste0(gdp_df$label_text, "<extra></extra>"))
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
  
  output$exchangerates <- renderTable({
    pairs <- c("USD/JPY", "USD/EUR", "USD/GBP", "USD/MXN")
    
    pair_labels <- c(
      USDJPY = "Japanese Yen",
      USDEUR = "Euro",
      USDGBP = "British Pound",
      USDMXN = "Mexican Peso"
    )
    
    e <- new.env()
    getFX(
      pairs,
      from = Sys.Date() - 1,
      to = Sys.Date(),
      env = e,
      verbose = FALSE,
      warning = TRUE,
      auto.assign = TRUE
    )
    
    lapply(ls(e), function(sym) {
      xts_obj <- get(sym, envir = e)
      last_row <- tail(xts_obj, 1)
      tibble(
        Currency = pair_labels[sym],
        Rate = as.numeric(last_row)
      )
    }) |>
      bind_rows()
  })
  
  #sector tab
  
  sector_returns <- reactive({
    df <- sector_data()
    req(!is.null(df) && nrow(df) > 0)
    
    df |>
      group_by(sector) |>
      arrange(date) |>
      summarize(
        start_price = first(close),
        end_price = last(close),
        period_return = (end_price / start_price - 1) * 100,
        .groups = "drop"
      )
  })
  
  output$sector_diverging_plot <- renderPlot({
    df <- sector_returns()
    req(nrow(df) > 0)
    
    df <- df |>
      filter(sector != "S&P 500") |>
      arrange(period_return) |>
      mutate(sector = as.factor(sector))
    
    ggplot(df, aes(x = sector, y = period_return)) +
      geom_segment(aes(xend = sector, yend = 0)) +
      geom_point(aes(color = period_return > 0), size = 4) +
      scale_color_manual(values = c("TRUE" = "#97E62C", "FALSE" = "#EA5050")) +
      geom_hline(yintercept = 0, color = "black") +
      scale_y_continuous(labels = label_percent(scale = 1)) +
      labs(
        x = NULL,
        y = "Return over Period"
      ) +
      theme_minimal() +
      theme(
        legend.position = "none",
        panel.grid.major.x = element_blank(),
        axis.text.x = element_text(size = 14)
      )
  })
  
  sectorArticles <- reactive({
    req(input$sector_choice)
    fetchArticles(sector_queries[[input$sector_choice]])
  }) |>
    bindCache(input$sector_choice)
  
  sectorIndex <- reactiveVal(1)
  
  observeEvent(input$sector_choice, {
    sectorIndex(1)
  })
  
  output$allSectorFeed <- renderUI({
    req(input$sector_choice == "All")
    articles <- sectorArticles()
    req(!is.null(articles) && nrow(articles) > 0)
    carouselUI(articles, sectorIndex(), "sector_prev", "sector_next")
  })
  
  sectorTimer <- reactiveTimer(6000)
  observeEvent(sectorTimer(), {
    n <- nrow(sectorArticles())
    sectorIndex(ifelse(sectorIndex() >= n, 1, sectorIndex() + 1))
  })
  observeEvent(input$sector_next, {
    n <- nrow(sectorArticles())
    sectorIndex(ifelse(sectorIndex() >= n, 1, sectorIndex() + 1))
  })
  observeEvent(input$sector_prev, {
    n <- nrow(sectorArticles())
    sectorIndex(ifelse(sectorIndex() <= 1, n, sectorIndex() - 1))
  })
  
  output$sectorFeed <- renderUI({
    articles <- sectorArticles()
    req(nrow(articles) > 0)
    carouselUI(articles, sectorIndex(), "sector_prev", "sector_next")
  })
  
  # Fetches all raw data
  sector_data_raw <- reactive({
    all_data <- lapply(names(sector_etfs), function(sector) {
      ticker <- sector_etfs[[sector]]
      tryCatch(
        {
          quantmod::getSymbols(ticker, src = "yahoo", auto.assign = TRUE)
          sym <- get(ticker)
          df <- data.frame(sym) |>
            clean_names() |>
            tibble::rownames_to_column(var = "date") |>
            filter(year(date) >= 2020)
          close_col <- grep("_close$", names(df), value = TRUE)[1]
          df <- df |> rename(close = all_of(close_col))
          df$date <- as.Date(df$date)
          df$ticker <- ticker
          df$sector <- sector
          df
        },
        error = function(e) NULL
      )
    })
    
    sp500 <- tryCatch(
      {
        quantmod::getSymbols("^GSPC", src = "yahoo", auto.assign = TRUE)
        df <- data.frame(GSPC) |>
          clean_names() |>
          tibble::rownames_to_column(var = "date") |>
          filter(year(date) >= 2020)
        close_col <- grep("_close$", names(df), value = TRUE)[1]
        df <- df |> rename(close = all_of(close_col))
        df$date <- as.Date(df$date)
        df$ticker <- "^GSPC"
        df$sector <- "S&P 500"
        df
      },
      error = function(e) NULL
    )
    
    bind_rows(all_data, sp500)
  })
  
  # Filters raw data, computes pct_performance
  sector_data <- reactive({
    df <- sector_data_raw()
    
    period <- if (input$sector_choice == "All") {
      input$all_period
    } else {
      input$individual_period
    }
    start_date <- timeframe_start(period)
    
    df |>
      filter(date >= start_date) |>
      group_by(sector) |>
      arrange(date) |>
      mutate(
        pct_performance = ((close / first(close)) - 1) * 100
      ) |>
      ungroup()
  })
  
  output$sector_plot <- renderPlotly({
    df <- sector_data()
    req(!is.null(df) && nrow(df) > 0 && input$sector_choice != "All")
    
    selected_ticker <- sector_etfs[[input$sector_choice]]
    
    df_filtered <- df[df$ticker %in% c("^GSPC", selected_ticker), ]
    
    ticker_colors <- c("^GSPC" = "#FFD960", "#00539B")
    names(ticker_colors)[2] <- selected_ticker
    
    df_filtered$label <- ifelse(
      df_filtered$ticker == "^GSPC",
      "S&P 500",
      df_filtered$sector
    )
    df_filtered$hover_text <- paste0(
      "<br>Date: ",
      format(df_filtered$date, "%Y-%m-%d"),
      "<br>Change: ",
      sprintf("%+.2f%%", df_filtered$pct_performance)
    )
    
    sector_name_str <- unique(df_filtered$label[
      df_filtered$ticker == selected_ticker
    ])
    
    df_filtered$label <- factor(
      df_filtered$label,
      levels = c("S&P 500", sector_name_str)
    )
    
    plot_colors <- c("#FFD960", "#00539B")
    names(plot_colors) <- c("S&P 500", sector_name_str)
    
    p <- ggplot(
      df_filtered,
      aes(
        x = date,
        y = pct_performance,
        color = label,
        group = ticker,
        text = hover_text
      )
    ) +
      geom_line(linewidth = 0.7) +
      scale_color_manual(
        values = plot_colors,
        labels = setNames(
          c(
            "S&P 500",
            unique(df_filtered$label[df_filtered$ticker == selected_ticker])
          ),
          c("^GSPC", selected_ticker)
        )
      ) +
      scale_y_continuous(
        labels = function(x) sprintf("%+.2f%%", x)
      ) +
      geom_hline(yintercept = 0, color = "#888888") +
      labs(
        x = NULL,
        y = NULL,
        color = NULL,
        title = NULL
      ) +
      theme_minimal() +
      theme(
        legend.position = "top",
        legend.justification = "left",
        panel.grid.major.x = element_blank(),
        panel.grid.minor = element_blank()
      )
    
    ggplotly(p, tooltip = "text") |>
      layout(
        yaxis = list(side = "right"),
        legend = list(orientation = "h", x = 0.05, y = 1.05),
        margin = list(r = 50, t = 80)
      )
  })
  
  output$sector_summary <- renderTable(
    {
      df_all <- sector_data_raw()
      req(!is.null(df_all) && nrow(df_all) > 0 && input$sector_choice != "All")
      
      ticker <- sector_etfs[[input$sector_choice]]
      
      compute_returns <- function(df, tkr) {
        s <- df |> filter(ticker == tkr) |> arrange(date)
        if (nrow(s) < 2) {
          return(rep(NA_real_, 6))
        }
        
        get_pct <- function(n_days) {
          rows <- tail(s, n_days)
          if (nrow(rows) < 2) {
            return(NA_real_)
          }
          (tail(rows$close, 1) / rows$close[1] - 1) * 100
        }
        
        full_s <- df_all |> filter(ticker == tkr) |> arrange(date)
        
        get_pct_since <- function(from_date) {
          rows <- full_s |> filter(date >= from_date)
          if (nrow(rows) < 2) {
            return(NA_real_)
          }
          (tail(rows$close, 1) / rows$close[1] - 1) * 100
        }
        
        c(
          get_pct(2),
          get_pct(6), # 5D (last 6 trading rows ~1 week)
          get_pct_since(Sys.Date() - months(1)),
          get_pct_since(Sys.Date() - months(6)),
          get_pct_since(Sys.Date() - years(1)),
          get_pct_since(Sys.Date() - years(5))
        )
      }
      
      fmt <- function(x) {
        if (is.na(x)) {
          return("N/A")
        }
        color <- ifelse(x >= 0, "#C2F2B6", "#F2B6B6")
        sprintf(
          "<span style='background:%s;padding:3px 8px;border-radius:4px;'>%+.2f%%</span>",
          color,
          x
        )
      }
      
      sector_vals <- compute_returns(df_all, ticker)
      sp_vals <- compute_returns(df_all, "^GSPC")
      
      tibble(
        Return = c(
          "Day",
          "5D",
          "1M",
          "6M",
          "1Y",
          "5Y"
        ),
        !!input$sector_choice := sapply(sector_vals, fmt),
        `S&P 500` = sapply(sp_vals, fmt)
      )
    },
    sanitize.text.function = function(x) x,
    align = "lcc",
    rownames = FALSE
  )
  
  output$sector_all_table <- renderTable(
    {
      df <- sector_data()
      req(!is.null(df) && nrow(df) > 0)
      
      results <- lapply(names(sector_etfs), function(sector) {
        etf <- sector_etfs[[sector]]
        s <- df |> filter(ticker == !!etf)
        if (nrow(s) == 0) {
          return(NULL)
        }
        pct <- (tail(s$close, 1) / tail(s$close, 2)[1] - 1) * 100
        color <- ifelse(pct >= 0, "#CAF590", "#F2B6B6")
        tibble(
          Sector = sector,
          `% Price Change` = sprintf(
            "<span style='background:%s;padding:3px 8px;border-radius:4px;'>%+.1f%%</span>",
            color,
            pct
          ),
          pct_raw = pct
        )
      }) |>
        bind_rows()
      
      results |> select(-pct_raw)
    },
    sanitize.text.function = function(x) x,
    align = "lc",
    rownames = FALSE
  )
}

shinyApp(ui = ui, server = server)
