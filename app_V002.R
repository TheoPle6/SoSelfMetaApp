### Shiny App - Meta-Analysis SoSelf 
library(tidyverse)
library(shiny)
library(plotly)
library(DT)
library(metafor)
library(rlang)  # for !!sym()

# Load your RData containing df_meta
load("02_MetaData_TEST_TM.Rdata")


# Choice vector for all selectInputs
choiceVec <- c(
  "Lab, field, class or online experiment"="study_type", 
  "Discipline"= "discipline", 
  "Country"="country",
  "Type of behavior" = "general_behavior",
  "Attitude, behavior or intention" =  "measure",
  "Type of reminder" =  "reminder_tool", 
  "Source of the reminder" =  "reminder_source",
  "The expected action is not mentionned, mentionned or clearly stated" = "reminder_action", 
  "The participant is active or not in the reminder" = "reminder_active", 
  "The reminder is kantian or consequentialist" = "reminder_principle",
  "Consequences are explicitely stated" = "reminder_targeted", 
  "Consequences the participant or others" = "reminder_MO",
  "The reminder refers to selfish actions" =  "reminder_selfish", 
  "Are there observers in the experiment" = "observer_dummy", 
  "Number of observers in the experiment" = "observer_size", 
  "Whether the participants were falsely told that they were observed" = "deceptive_observation_dummy",
  "Whether the observers and the observed played together" = "external_dummy", 
  "Whether the observers played before observing" = "active_dummy",
  "Whether the participants were anonymous" =  "anonymous_dummy",
  "Whether participants observe what their opponents are playing (DalBo2014)" =  "observe_before_game_dummy",
  "Control or Placebo group" = "control_type",
  "Whether individual data is included" =  "data_included",
  "Show-up fee in currency units" =  "showupfee_CU", 
  "Show-up fee in experimental currency units" = "showupfee_ECU"
)

# ------------------- UI -------------------
ui <- navbarPage(
  title = "Meta-Analysis SoSelf V0",
  windowTitle = "SoSelf V0",
  
  # ===== Overview Tab =====
  tabPanel("Overview",
           fluidRow(
             column(12,
                    h2("Meta-Analysis Overview", style = "text-align: center; margin-bottom: 30px;"),
                    fluidRow(
                      column(3, div(class="well", h4("Total Studies", style="text-align:center;"),
                                    h2(textOutput("total_studies"), style="text-align:center; color:#3498db;"))),
                      column(3, div(class="well", h4("Average SMD", style="text-align:center;"),
                                    h2(textOutput("avg_smd"), style="text-align:center; color:#27ae60;"))),
                      column(3, div(class="well", h4("I² Statistic", style="text-align:center;"),
                                    h2(textOutput("I2_value"), style="text-align:center; color:#e74c3c;"))),
                      column(3, div(class="well", h4("95% CI", style="text-align:center;"),
                                    h2(textOutput("ci_value"), style="text-align:center; color:#9b59b6;")) )
                    ),
                    br(),
                    fluidRow(
                      column(6, sliderInput("forest_studies", "Number of studies to display:", min = 1, max = nrow(df_meta), value = nrow(df_meta), step = 1)),
                      column(6, selectInput("forest_sort", "Sort studies by:",
                                            choices = c("Effect size" = "SMD", "Standard error" = "seSDM"),
                                            selected = "SMD"))
                    ),
                    fluidRow(
                      column(12, sliderInput("trimInput", "Trim extremes (%)", min = 0, max = 25, value = 0, step = 1))
                    ),
                    # Discipline filter for Funnel Plot
                    fluidRow(
                      column(4, selectInput("funnel_discipline", "Filter Funnel Plot by Discipline:",
                                            choices = c("all", sort(unique(df_meta$discipline))),
                                            selected = "all"))
                    ),
                    br(),
                    h3("Forest Plot", style = "text-align:center; margin: 20px 0;"),
                    plotlyOutput("forest_plot", height = "650px"),
                    br(),
                    h3("Funnel Plot", style = "text-align:center; margin: 20px 0;"),
                    plotlyOutput("funnel_plot", height = "500px"),
                    br(),
                    h3("Galbraith (Radial) Plot", style = "text-align:center; margin: 20px 0;"),
                    plotlyOutput("galbraith_plot", height = "500px")
             )
           )
  ),
  
  # ===== Interactive Analysis Tab =====
  tabPanel("Interactive Analysis",
           sidebarLayout(
             sidebarPanel(
               # Dynamic country filter
               uiOutput("countryOutput"),
               
               # Variable for grouping (1st and 2nd graphs)
               selectInput("typeInput", "Choose a category to group over", choices = choiceVec, selected="reminder_tool"),
               
               # SMD numeric filter
               sliderInput("SMDInput", "Standardised Mean Difference", min=-3, max=7, value=c(-3, 7)),
               
               # Control group filter
               checkboxGroupInput("checkbox", "Type of control group", choices=c("Control", "Placebo"), selected=c("Control", "Placebo")),
               
               # x and y axes for 3rd graph
               selectInput("typeInput_x", "Choose x-axis variable for graph 3:", choices = names(df_meta), selected="reminder_tool"),
               selectInput("typeInput_y", "Choose y-axis variable for graph 3:", choices = names(df_meta), selected="reminder_source")
             ),
             mainPanel(
               plotlyOutput("coolplot"),
               verbatimTextOutput("plot_hoverinfo"),
               br(), br(),
               plotOutput("boxplot"),
               br(), br(),
               tableOutput("summary_results"),
               br(), br(),
               plotlyOutput("focusreminder")
             )
           )
  ),
  
  # ===== Included Studies Tab =====
  tabPanel("Included Studies",
           fluidRow(
             column(12,
                    h2("Studies Included in Meta-Analysis", style = "text-align: center; margin-bottom: 30px;"),
                    
                    # Filters
                    fluidRow(
                      column(4,
                             selectInput("table_discipline", "Filter by Discipline:", choices = NULL, selected = "all")
                      ),
                      column(4,
                             selectInput("table_country", "Filter by Country:", choices = NULL, selected = "all")
                      ),
                      column(4,
                             numericInput("table_year_min", "Minimum Publication Year:", value = 2000, min = 1990, max = 2025, step = 1)
                      )
                    ),
                    
                    br(),
                    
                    # Export CSV
                    downloadButton("download_table", "Download Table as CSV", class = "btn-primary", style = "margin-bottom: 20px;"),
                    
                    # Table
                    DT::dataTableOutput("studies_table")
             )
           )
  )
)

# ------------------- Server -------------------
server <- function(input, output, session) {
  
  safe_input <- function(x, default) if (is.null(x)) default else x
  
  # Helper to standardize variable names
  get_col <- function(df, candidates) {
    found <- intersect(candidates, names(df))
    if (length(found) == 0) return(NULL)
    df[[found[1]]]
  }
  
  # ----- Selected Data for Overview Tab -----
  # ----- Selected Data for Overview Tab -----
  selected_data <- reactive({
    req(exists("df_meta"))
    data <- df_meta
    if (nrow(data) == 0) return(data.frame())
    
    n <- as.integer(safe_input(input$forest_studies, 10))
    sort_col <- safe_input(input$forest_sort, "SMD")
    
    # Rename variables if needed
    if (!"SMD" %in% names(data)) {
      stop("Your data must include a column named 'SMD' for effect sizes.")
    }
    if (!"seSDM" %in% names(data)) {
      # Try alternative names if seSDM not found
      alt <- intersect(c("Se", "se", "se_SMD"), names(data))
      if (length(alt) > 0) data$seSDM <- data[[alt[1]]]
    }
    
    # --- Filter by discipline if selected ---
    if("discipline" %in% names(data) && !is.null(input$table_discipline) && input$table_discipline != "all") {
      data <- data %>% filter(discipline == input$table_discipline)
    }
    
    # Arrange by chosen column
    data <- data %>% arrange(.data[[sort_col]])
    
    # Trim extremes
    trim_pct <- safe_input(input$trimInput, 0)
    if (!is.null(trim_pct) && trim_pct > 0 && "seSDM" %in% names(data)) {
      q_low  <- quantile(data$seSDM, probs = trim_pct/100, na.rm = TRUE)
      q_high <- quantile(data$seSDM, probs = 1 - trim_pct/100, na.rm = TRUE)
      data <- data %>% filter(!is.na(seSDM) & seSDM >= q_low & seSDM <= q_high)
    }
    
    head(data, n = min(n, nrow(data)))
  })
  
  # ---- Overview Stats ----
  output$total_studies <- renderText({ as.character(nrow(selected_data())) })
  
  output$avg_smd <- renderText({
    s <- selected_data()
    if (nrow(s) == 0) return("-")
    sprintf("%.3f", mean(s$SMD, na.rm = TRUE))
  })
  
  output$I2_value <- renderText({
    s <- selected_data()
    if (nrow(s) < 2 || !"seSDM" %in% names(s)) return("-")
    ok_idx <- which(!is.na(s$SMD) & !is.na(s$seSDM))
    if (length(ok_idx) < 2) return("-")
    tryCatch({
      res <- rma(yi = s$SMD[ok_idx], sei = s$seSDM[ok_idx], method = "REML")
      sprintf("%.1f%%", res$I2)
    }, error = function(e) "-")
  })
  
  output$ci_value <- renderText({
    s <- selected_data()
    if (nrow(s) < 2 || !"seSDM" %in% names(s)) return("-")
    ok_idx <- which(!is.na(s$SMD) & !is.na(s$seSDM))
    if (length(ok_idx) < 2) return("-")
    tryCatch({
      res <- rma(yi = s$SMD[ok_idx], sei = s$seSDM[ok_idx], method = "REML")
      paste0("[", round(res$ci.lb, 3), "; ", round(res$ci.ub, 3), "]")
    }, error = function(e) "-")
  })
  
  # ---- Forest Plot ----
  output$forest_plot <- renderPlotly({
    data <- selected_data()
    if (nrow(data) == 0) return(plotly_empty() %>% layout(title = "No data available"))
    
    # Compute or use existing CI
    data <- data %>%
      mutate(
        ci_lower = if ("CI_l" %in% names(.)) CI_l else SMD - 1.96 * seSDM,
        ci_upper = if ("CI_h" %in% names(.)) CI_h else SMD + 1.96 * seSDM,
        y_pos = nrow(.) : 1,
        weight = 1 / (seSDM^2)
      )
    
    # Compute overall weighted mean
    overall <- tryCatch({
      effect <- weighted.mean(data$SMD, data$weight, na.rm = TRUE)
      se <- sqrt(1 / sum(data$weight, na.rm = TRUE))
      data.frame(SMD = effect,
                 ci_lower = effect - 1.96 * se,
                 ci_upper = effect + 1.96 * se,
                 y_pos = 0)
    }, error = function(e) NULL)
    
    gg <- ggplot(data, aes(x = SMD, y = y_pos,
                           text = paste0("Study: ", uniqueid,
                                         "<br>SMD: ", round(SMD, 3),
                                         "<br>95% CI: [", round(ci_lower, 3),
                                         "; ", round(ci_upper, 3), "]"))) +
      geom_point() +
      geom_segment(aes(x = ci_lower, xend = ci_upper, y = y_pos, yend = y_pos)) +
      geom_vline(xintercept = 0, linetype = "dashed") +
      theme_minimal() +
      labs(x = "SMD", y = "")
    
    if (!is.null(overall)) {
      gg <- gg +
        geom_point(data = overall, aes(x = SMD, y = y_pos),
                   color = "red", size = 4, shape = 18, inherit.aes = FALSE) +
        geom_segment(data = overall, aes(x = ci_lower, xend = ci_upper, y = y_pos, yend = y_pos),
                     color = "red", inherit.aes = FALSE)
    }
    
    ggplotly(gg, tooltip = "text")
  })
  
  # ---- Funnel Plot ----
  output$funnel_plot <- renderPlotly({
    data <- selected_data()
    req(nrow(data) > 0)
    
    # Filter by discipline if selected
    if("discipline" %in% names(data) && !is.null(input$funnel_discipline) && input$funnel_discipline != "all") {
      data <- data %>% filter(discipline == input$funnel_discipline)
    }
    
    if (!"SMD" %in% names(data)) return(plotly_empty() %>% layout(title = "No SMD column"))
    
    data <- data %>%
      mutate(se_use = as.numeric(seSDM)) %>%  # Ensure numeric
      filter(!is.na(SMD), !is.na(se_use)) # filter unrealistic SEs
    
    if (nrow(data) < 3) return(plotly_empty() %>% layout(title = "Not enough data"))
    
    if (!"uniqueid" %in% names(data)) data$uniqueid <- seq_len(nrow(data))
    
    data$w <- 1 / (data$seSMD^2)
    mean_SMD <- weighted.mean(data$SMD, w = data$w, na.rm = TRUE)
    
    # Safe SE values for funnel lines
    se_vals <- seq(min(data$seSMD), max(data$seSMD), length.out = 100)
    upper <- mean_SMD + 1.96 * se_vals
    lower <- mean_SMD - 1.96 * se_vals
    
    plot_ly() %>%
      add_trace(
        data = data,
        x = ~SMD, y = ~seSMD, type = "scatter", mode = "markers",
        marker = list(size = 8, color = "#6A0DAD", opacity = 0.8),
        text = ~paste0("Study: ", uniqueid,
                       "<br>SMD: ", round(SMD,3),
                       "<br>SE: ", round(se_use,3)),
        hoverinfo = "text",
        name = "Studies"
      ) %>%
      add_lines(x = upper, y = se_vals, line = list(dash = "dash", color = "gray50"),
                name = "Upper 95% CI") %>%
      add_lines(x = lower, y = se_vals, line = list(dash = "dash", color = "gray50"),
                name = "Lower 95% CI") %>%
      add_lines(x = c(mean_SMD, mean_SMD),
                y = c(min(data$seSMD), max(data$seSMD)),
                line = list(color = "red"),
                name = "Mean SMD") %>%
      layout(title = "",
             xaxis = list(title = "SMD"),
             yaxis = list(title = "Standard Error", autorange = "reversed"),
             showlegend = TRUE)
  })
  
  # --- Galbraith (Radial) Plot ---
  output$galbraith_plot <- renderPlotly({
    data <- selected_data()
    req(nrow(data) > 0)
    
    if (!"SMD" %in% names(data)) return(plotly_empty() %>% layout(title = "No SMD column"))
    
    data <- data %>%
      mutate(se_use = seSDM) %>%
      filter(!is.na(SMD), !is.na(se_use))
    
    if (nrow(data) < 3) return(plotly_empty() %>% layout(title = "Not enough data"))
    if (!"uniqueid" %in% names(data)) data$uniqueid <- seq_len(nrow(data))
    
    data <- data %>% mutate(precision = 1 / seSMD, z_score = SMD / seSMD)
    fit <- tryCatch(lm(z_score ~ 0 + precision, data = data), error = function(e) NULL)
    slope <- if (!is.null(fit)) coef(fit)[[1]] else 0
    
    prec_seq <- seq(min(data$precision), max(data$precision), length.out = 100)
    upper <- slope * prec_seq + 1.96
    lower <- slope * prec_seq - 1.96
    
    plot_ly() %>%
      add_trace(data = data, x = ~precision, y = ~z_score, type = "scatter", mode = "markers",
                marker = list(size = 8, color = "#0072B2", opacity = 0.8),
                text = ~paste0("Study: ", uniqueid,
                               "<br>SMD: ", round(SMD,3),
                               "<br>SE: ", round(seSMD,3),
                               "<br>Z: ", round(z_score,3)),
                hoverinfo = "text",
                name = "Studies") %>%
      add_lines(x = prec_seq, y = slope * prec_seq, line = list(color = "red"),
                name = "Regression Line") %>%
      add_lines(x = prec_seq, y = upper, line = list(dash = "dash", color = "gray50"),
                name = "Upper 95% CI") %>%
      add_lines(x = prec_seq, y = lower, line = list(dash = "dash", color = "gray50"),
                name = "Lower 95% CI") %>%
      layout(title = "",
             xaxis = list(title = "Precision (1/SE)"),
             yaxis = list(title = "Standardized Effect (SMD/SE)"),
             showlegend = TRUE)
  })

  
  # ---- Reactive dataset for Interactive tab ----
  graph_data <- reactive({
    df <- selected_data()
    req(nrow(df) > 0)
    df <- df %>% filter(SMD >= input$SMDInput[1], SMD <= input$SMDInput[2])
    if("control_type" %in% names(df)){
      df <- df %>% filter(control_type %in% input$checkbox)
    }
    df
  })
  
  # ---- Graph 1 ----
  output$coolplot <- renderPlotly({
    df <- graph_data()
    req(nrow(df) > 0)
    group_means <- df %>% group_by(.data[[input$typeInput]]) %>% summarise(mean_SMD = mean(SMD, na.rm = TRUE), .groups = "drop")
    p <- ggplot(df, aes_string(x = input$typeInput, y = "SMD",
                               text = "paste0('Study: ', uniqueid, '<br>SMD: ', round(SMD,3))")) +
      geom_jitter(width = 0.2, height = 0, color = "blue") +
      theme_minimal() +
      labs(y = "SMD", x = input$typeInput) +
      geom_point(data = group_means, aes_string(x = input$typeInput, y = "mean_SMD",
                                                text = "paste0('Mean SMD: ', round(mean_SMD,3))"),
                 color = "red", size = 4, shape = 18, inherit.aes = FALSE)
    ggplotly(p, tooltip = "text")
  })
  
  # ---- Hover info ----
  output$plot_hoverinfo <- renderPrint({
    d <- event_data("plotly_hover", source = "coolplot")
    if(is.null(d)) "Hover over a point to see info" else d
  })
  
  # ---- Graph 2 ----
  output$boxplot <- renderPlot({
    df <- graph_data()
    req(nrow(df) > 0)
    ggplot(df, aes_string(x = input$typeInput, y = "SMD")) +
      geom_boxplot(fill = "lightblue") +
      theme_minimal() +
      labs(y = "SMD", x = input$typeInput)
  })
  
  # ---- Summary table ----
  output$summary_results <- renderTable({
    df <- graph_data()
    req(nrow(df) > 0)
    df %>% group_by(.data[[input$typeInput]]) %>%
      summarise(n = n(), mean_SMD = mean(SMD, na.rm = TRUE), sd_SMD = sd(SMD, na.rm = TRUE), .groups = "drop")
  })
  
  # ---- Graph 3 ----
  output$focusreminder <- renderPlotly({
    df <- graph_data()
    req(nrow(df) > 0)
    
    xvar <- "reminder_tool"
    yvar <- "reminder_source"
    
    # --- 1. Aggregate once per combination ---
    summary_df <- df %>%
      filter(!is.na(.data[[xvar]]), !is.na(.data[[yvar]])) %>%
      group_by(.data[[xvar]], .data[[yvar]]) %>%
      summarise(
        n        = n(),
        mean_SMD = mean(SMD, na.rm = TRUE),
        sd_SMD   = sd(SMD, na.rm = TRUE),
        se       = sd_SMD / sqrt(n),
        ci_low   = mean_SMD - 1.96 * se,
        ci_high  = mean_SMD + 1.96 * se,
        .groups  = "drop"
      ) %>%
      filter(!is.na(mean_SMD))
    
    if (nrow(summary_df) == 0)
      return(plotly_empty() %>% layout(title = "No grouped data available"))
    
    # --- 2. Make sure we plot only the summary table ---
    p <- ggplot(data = summary_df, aes_string(x = xvar, y = yvar)) +
      geom_tile(
        aes(
          fill = mean_SMD,
          text = paste0(
            "<b>", .data[[xvar]], " × ", .data[[yvar]], "</b><br>",
            "Mean SMD: ", round(mean_SMD, 3),
            "<br>95% CI [", round(ci_low, 3), "; ", round(ci_high, 3), "]",
            "<br>n = ", n
          )
        ),
        color = "white"
      ) +
      scale_fill_gradient2(
        low = "#4575b4", mid = "white", high = "#d73027",
        midpoint = 0, name = "Mean SMD"
      ) +
      theme_minimal(base_size = 13) +
      theme(
        axis.text.x = element_text(angle = 45, hjust = 1),
        panel.grid  = element_blank()
      ) +
      labs(
        x = "Reminder tool",
        y = "Reminder source",
        title = "Average SMD by Reminder Tool × Source"
      )
    
    ggplotly(p, tooltip = "text") %>%
      layout(hoverlabel = list(bgcolor = "white", font = list(size = 12)))
  })
  
  # ---- Included Studies Data (independent of forest plot) ----
  included_data <- reactive({ df_meta })
  
  # ---- Update dynamic filters ----
  observe({
    df <- df_meta
    # Only create filters if these columns exist
    if("discipline" %in% names(df)) {
      updateSelectInput(session, "table_discipline",
                        choices = c("all", sort(unique(df$discipline))),
                        selected = "all")
    }
    if("country" %in% names(df)) {
      updateSelectInput(session, "table_country",
                        choices = c("all", sort(unique(df$country))),
                        selected = "all")
    }
  })
  
  # ---- Filtered studies table ----
  # Reactive filtered dataset
  filtered_studies <- reactive({
    df <- df_meta
    
    # Apply filters only if the columns exist
    if("discipline" %in% names(df) && input$table_discipline != "all") {
      df <- df %>% filter(discipline == input$table_discipline)
    }
    if("country" %in% names(df) && input$table_country != "all") {
      df <- df %>% filter(country == input$table_country)
    }
    if("year" %in% names(df)) {
      df <- df %>% filter(year >= input$table_year_min)
    }
    
    df
  })
  
  # Render DT table dynamically
  output$studies_table <- DT::renderDataTable({
    df <- filtered_studies()
    
    # If empty, show a message
    if(nrow(df) == 0) return(DT::datatable(data.frame(Message="No studies found.")))
    
    # Define preferred columns
    preferred_cols <- c("studyid", "publication_year", "article_name", "journal_name", "study_type", "baseline_type", "country")
    
    # Keep only the columns that exist in df
    cols_to_show <- intersect(preferred_cols, names(df))
    
    # Otherwise, show all columns dynamically
    DT::datatable(df[, cols_to_show, drop=FALSE],
                  rownames = FALSE,
                  options = list(pageLength = 10, autoWidth = TRUE, scrollX = TRUE))
  })
  
  # ---- CSV download ----
  output$download_table <- downloadHandler(
    filename = function() { paste0("included_studies_", Sys.Date(), ".csv") },
    content = function(file) {
      # Subset only the columns currently displayed
      displayed_vars <- colnames(filtered_studies()) # replace this with actual displayed column vector
      data_to_download <- filtered_studies()[, displayed_vars, drop = FALSE]
      
      write.csv(data_to_download, file, row.names = FALSE)
    }
  )
}

# ------------------- Run App -------------------
shinyApp(ui, server)