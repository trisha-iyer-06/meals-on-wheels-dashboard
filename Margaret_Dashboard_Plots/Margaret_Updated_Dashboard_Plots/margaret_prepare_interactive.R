# Build every fiscal year using the original app_visualizations.qmd logic.
# Run this script from the RStudio project root.

margaret_build_all_years <- function(
    qmd_file = NULL,
    clients_file = NULL,
    waitlist_file = NULL,
    output_file = file.path(
      "Margaret_Dashboard_Plots",
      "margaret_interactive_data.rds"
    )
) {
  
  if (!requireNamespace("knitr", quietly = TRUE)) {
    stop("Install knitr first: install.packages('knitr')")
  }
  
  if (!dir.exists(dirname(output_file))) {
    stop(
      "Open the RStudio project containing Margaret_Dashboard_Plots first."
    )
  }
  
  
  # Choose the three source files.
  
  if (is.null(qmd_file)) {
    message("1 of 3: Choose app_visualizations.qmd")
    qmd_file <- file.choose()
  }
  
  if (is.null(clients_file)) {
    message(
      "2 of 3: Choose the Duke Analysis CLIENTS Excel workbook"
    )
    clients_file <- file.choose()
  }
  
  if (is.null(waitlist_file)) {
    message(
      "3 of 3: Choose the Duke WAITING LIST Excel workbook"
    )
    waitlist_file <- file.choose()
  }
  
  qmd_file <- normalizePath(
    qmd_file,
    winslash = "/",
    mustWork = TRUE
  )
  
  clients_file <- normalizePath(
    clients_file,
    winslash = "/",
    mustWork = TRUE
  )
  
  waitlist_file <- normalizePath(
    waitlist_file,
    winslash = "/",
    mustWork = TRUE
  )
  
  
  # Extract R code without rendering a PDF or changing the QMD.
  
  temporary_script <- tempfile(fileext = ".R")
  
  on.exit(
    unlink(temporary_script),
    add = TRUE
  )
  
  knitr::purl(
    input = qmd_file,
    output = temporary_script,
    documentation = 0,
    quiet = TRUE
  )
  
  code <- paste(
    readLines(temporary_script, warn = FALSE),
    collapse = "\n"
  )
  
  
  # Replace the original filenames with environment variables.
  
  original <- c(
    '"Duke Analysis_Clients 2022-2026 (2).xlsx"',
    '"Duke_ Waiting List_FY2026 by month (redacted) (1).xlsx"',
    'selected_fy <- "FY26"'
  )
  
  replacement <- c(
    "margaret_clients_file",
    "margaret_waitlist_file",
    "selected_fy <- margaret_fy_to_build"
  )
  
  for (i in seq_along(original)) {
    
    if (!grepl(original[i], code, fixed = TRUE)) {
      stop(
        "The QMD does not match the supplied version. Check its import and selected_fy lines."
      )
    }
    
    code <- gsub(
      original[i],
      replacement[i],
      code,
      fixed = TRUE
    )
  }
  
  # Remove the unused column-deletion step from the original QMD.
  code <- gsub(
    "select(-c(x5, x6, x10, x11)) |>",
    "",
    code,
    fixed = TRUE
  )
  
  expressions <- parse(text = code)
  
  
  # Build summaries for each fiscal year.
  
  bundle <- list(
    annual = NULL,
    by_fy = list()
  )
  
  audit <- list()
  
  for (fy in paste0("FY", 22:26)) {
    
    message("Preparing ", fy, "...")
    
    e <- new.env(parent = globalenv())
    
    e$margaret_clients_file <- clients_file
    e$margaret_waitlist_file <- waitlist_file
    e$margaret_fy_to_build <- fy
    
    invisible(
      capture.output(
        suppressMessages(
          eval(expressions, envir = e)
        )
      )
    )
    
    stopifnot(
      identical(e$selected_fy, fy)
    )
    
    
    # The annual chart already includes every fiscal year.
    
    if (is.null(bundle$annual)) {
      bundle$annual <- dplyr::select(
        e$annual_counts,
        -dplyr::any_of("n")
      )
    }
    
    
    # Store this year's detailed summaries and context.
    
    bundle$by_fy[[fy]] <- list(
      
      data = list(
        
        plot_2 = dplyr::rename(
          e$service_counts,
          category = service_type
        ),
        
        plot_3 = dplyr::rename(
          e$funding_counts,
          category = funding_group
        ),
        
        plot_4 = dplyr::rename(
          e$age_counts,
          category = age_group
        ),
        
        plot_5 = dplyr::rename(
          e$race_counts,
          category = race
        ),
        
        plot_6 = e$veteran_counts
      ),
      
      context = list(
        period_title = e$period_title,
        population_subtitle = e$population_subtitle,
        age_reference = e$age_reference,
        
        total_served = e$total_served,
        total_waitlisted = e$total_waitlisted,
        
        service_note = e$service_note,
        overlap_note = e$overlap_note,
        comparison_note = e$comparison_note
      )
    )
    
    
    # Create the preparation check table.
    
    audit[[fy]] <- data.frame(
      fiscal_year = fy,
      
      served = e$total_served,
      
      waitlisted_applicant_ids = e$total_waitlisted,
      
      age_reference = e$age_reference,
      
      observed_months =
        e$selected_coverage$observed_months,
      
      expected_months =
        e$selected_coverage$expected_months
    )
  }
  
  
  # Save only after every fiscal year has completed.
  
  bundle$checks <- dplyr::bind_rows(audit)
  
  saveRDS(
    bundle,
    output_file
  )
  
  print(
    bundle$checks,
    row.names = FALSE
  )
  
  message(
    "Prepared detailed summaries: ",
    paste(
      names(bundle$by_fy),
      collapse = ", "
    )
  )
  
  invisible(bundle)
}

margaret_build_all_years()
