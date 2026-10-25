margaret_bundle_path <- file.path(
  "Margaret_Dashboard_Plots",
  "margaret_interactive_data.rds"
)

if (!file.exists(margaret_bundle_path)) {
  stop(
    "Run source('Margaret_Dashboard_Plots/margaret_prepare_interactive.R') first."
  )
}

margaret_bundle <- readRDS(margaret_bundle_path)

stopifnot(length(margaret_bundle$by_fy) > 0L)

margaret_years <- sort(names(margaret_bundle$by_fy))

margaret_year_choices <- setNames(
  margaret_years,
  
  vapply(
    margaret_bundle$by_fy[margaret_years],
    function(x) {
      x$context$period_title
    },
    character(1)
  )
)

margaret_default_fy <- tail(margaret_years, 1)


# Wrap long labels for Plotly.

margaret_html <- function(x, width = 28) {
  x <- as.character(
    htmltools::htmlEscape(
      stringr::str_wrap(
        as.character(x),
        width = width
      )
    )
  )
  
  gsub("\n", "<br>", x, fixed = TRUE)
}


# Respect existing hidden flags in labels and tooltips.

margaret_display_data <- function(data) {
  data$.hidden <- is.na(data$hidden) | data$hidden |
    is.na(data$n_plot) | is.na(data$share_plot)
  
  data$n_plot[data$.hidden] <- NA_real_
  data$share_plot[data$.hidden] <- NA_real_
  
  data$.count <- ifelse(
    data$.hidden,
    "Suppressed",
    scales::comma(data$n_plot, accuracy = 1)
  )
  
  data$.share <- ifelse(
    data$.hidden,
    "Suppressed",
    scales::percent(data$share_plot, accuracy = 0.1)
  )
  
  data
}


# Shared chart appearance.

margaret_finish_plot <- function(
    p, xaxis, yaxis,
    legend = FALSE, right = 65
) {
  
  p <- plotly::layout(
    p,
    
    xaxis = xaxis,
    yaxis = yaxis,
    
    barmode = "group",
    bargap = 0.28,
    bargroupgap = 0.12,
    
    showlegend = legend,
    
    legend = list(
      orientation = "h",
      x = 0,
      y = -0.18
    ),
    
    font = list(
      family = "Arial, sans-serif",
      size = 13,
      color = "#243247"
    ),
    
    paper_bgcolor = "white",
    plot_bgcolor = "white",
    
    margin = list(
      l = 15,
      r = right,
      t = 20,
      b = 70
    ),
    
    hoverlabel = list(
      bgcolor = "white",
      align = "left"
    )
  )
  
  plotly::config(
    p,
    displayModeBar = FALSE,
    responsive = TRUE
  )
}


# Shared horizontal bar chart.

margaret_bar_plot <- function(
    data,
    display = "count",
    grouped = FALSE
) {
  
  d <- margaret_display_data(data)
  
  category_order <- if (is.factor(d$category)) {
    rev(levels(d$category))
  } else {
    unique(as.character(d$category))
  }
  
  d$.group <- if (grouped) {
    as.character(d$population)
  } else {
    "Served"
  }
  
  d$.value <- if (display == "share") {
    d$share_plot
  } else {
    d$n_plot
  }
  
  d$.label <- if (display == "share") {
    d$.share
  } else {
    d$.count
  }
  
  d$.value[d$.hidden] <- 0
  
  d$.hover <- paste0(
    "<b>",
    margaret_html(d$category, 38),
    "</b><br>",
    
    if (grouped) {
      paste0(d$.group, "<br>")
    } else {
      ""
    },
    
    ifelse(
      d$.group == "Waitlisted",
      "Distinct applicant IDs: ",
      "Distinct people: "
    ),
    
    d$.count,
    
    "<br>Share of ",
    
    ifelse(
      d$.group == "Waitlisted",
      "waitlisted applicants: ",
      "people served: "
    ),
    
    d$.share
  )
  
  palette <- c(
    Served = "#012169",
    Waitlisted = "#C38218"
  )
  
  d$.group <- factor(
    d$.group,
    levels = c("Served", "Waitlisted")
  )
  
  p <- plotly::plot_ly(
    data = d[, c(
      "category",
      ".group",
      ".value",
      ".label",
      ".hover"
    )],
    
    x = ~.value,
    y = ~category,
    
    type = "bar",
    orientation = "h",
    
    color = ~.group,
    colors = palette,
    
    text = ~.label,
    textposition = "outside",
    textfont = list(size = 12),
    
    cliponaxis = FALSE,
    
    hovertext = ~.hover,
    hovertemplate = "%{hovertext}<extra></extra>"
  )
  
  xaxis <- list(
    title = if (display == "share") {
      if (grouped) {
        "Share of each population"
      } else {
        "Share of people served"
      }
    } else if (grouped) {
      "Distinct people / applicant IDs"
    } else {
      "Distinct people"
    },
    
    tickformat = if (display == "share") {
      ".0%"
    } else {
      ",d"
    },
    
    range = c(
      0,
      
      if (display == "share") {
        1.18
      } else {
        max(c(1, d$.value), na.rm = TRUE) * 1.32
      }
    ),
    
    fixedrange = TRUE,
    showgrid = TRUE,
    gridcolor = "#E8EDF3",
    zeroline = FALSE,
    automargin = TRUE
  )
  
  if (display == "share") {
    xaxis$tickvals <- seq(0, 1, 0.2)
  }
  
  yaxis <- list(
    title = "",
    
    categoryorder = "array",
    categoryarray = category_order,
    
    tickmode = "array",
    tickvals = category_order,
    
    ticktext = margaret_html(
      category_order,
      if (grouped) 30 else 22
    ),
    
    autorange = "reversed",
    fixedrange = TRUE,
    
    showgrid = FALSE,
    zeroline = FALSE,
    automargin = TRUE
  )
  
  margaret_finish_plot(
    p,
    xaxis,
    yaxis,
    legend = grouped
  )
}


# Annual service reach chart.

margaret_annual_plot <- function() {
  
  d <- margaret_bundle$annual
  
  hidden <- is.na(d$hidden) | d$hidden | is.na(d$n_plot)
  
  values <- ifelse(hidden, 0, d$n_plot)
  
  labels <- ifelse(
    hidden,
    "Suppressed",
    scales::comma(d$n_plot, accuracy = 1)
  )
  
  hover <- paste0(
    "<b>",
    margaret_html(d$period_label),
    "</b>",
    
    "<br>Distinct people: ",
    labels,
    
    "<br>Fiscal year: ",
    format(d$fy_start, "%d %b %Y"),
    " to ",
    format(d$fy_end, "%d %b %Y"),
    
    "<br>Records counted through: ",
    format(d$cutoff, "%d %b %Y"),
    
    "<br>",
    
    ifelse(
      d$partial,
      "Partial fiscal-year window",
      "Full fiscal-year window"
    )
  )
  
  p <- plotly::plot_ly(
    x = as.character(d$fy),
    y = values,
    
    type = "bar",
    
    marker = list(
      color = "#012169"
    ),
    
    text = labels,
    textposition = "outside",
    cliponaxis = FALSE,
    
    hovertext = hover,
    hovertemplate = "%{hovertext}<extra></extra>"
  )
  
  margaret_finish_plot(
    p,
    
    xaxis = list(
      title = "Fiscal year (July-June)",
      
      categoryorder = "array",
      categoryarray = as.character(d$fy),
      
      fixedrange = TRUE
    ),
    
    yaxis = list(
      title = "Distinct people",
      tickformat = ",d",
      
      range = c(
        0,
        max(c(1, values), na.rm = TRUE) * 1.18
      ),
      
      gridcolor = "#E8EDF3",
      zeroline = FALSE,
      fixedrange = TRUE,
      automargin = TRUE
    ),
    
    right = 25
  )
}