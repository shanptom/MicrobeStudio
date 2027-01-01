# Indicator Taxa Module Server
# IndVal permutation test, plus an exploratory XGBoost + SHAP view

indicator_server <- function(input, output, session, final_physeq, analysis_ready) {
  # Source SHAP analysis functions
  source("src/shap.R", local = TRUE)

  # Indicator variable selector
  output$indicator_variable_selector <- renderUI({
    req(final_physeq())
    df <- as.data.frame(sample_data(final_physeq()))
    categorical_cols <- names(df)[sapply(df, function(x) is.character(x) || is.factor(x))]
    selectInput("indicator_var", "Select Metadata Variable:", choices = categorical_cols)
  })

  # Group 1 selector
  output$indicator_group1_selector <- renderUI({
    req(final_physeq(), input$indicator_var)
    choices <- unique(as.data.frame(sample_data(final_physeq()))[[input$indicator_var]])
    selectInput("indicator_group1", "Select Group 1 (will be coded as 1):", choices = choices, selected = choices[1])
  })

  # Group 2 selector
  output$indicator_group2_selector <- renderUI({
    req(final_physeq(), input$indicator_var)
    choices <- unique(as.data.frame(sample_data(final_physeq()))[[input$indicator_var]])
    selectInput("indicator_group2", "Select Group 2 (will be coded as 0):", choices = choices, selected = choices[2])
  })

  # Results belong to one dataset; clear them when it changes
  indicator_results <- reactiveVal(NULL)
  observeEvent(final_physeq(), ignoreNULL = FALSE, indicator_results(NULL))

  observeEvent(input$run_indicator_analysis, {
    req(final_physeq(), input$indicator_var, input$indicator_group1, input$indicator_group2)
    g1 <- input$indicator_group1
    g2 <- input$indicator_group2
    indicator_results(NULL)
    fail <- function(msg) showNotification(msg, type = "error", duration = 12)
    if (g1 == g2) return(fail("Group 1 and Group 2 must be different."))

    shap <- identical(input$indicator_method, "shap")
    values <- as.character(sample_data(final_physeq())[[input$indicator_var]])
    n <- c(sum(values == g1, na.rm = TRUE), sum(values == g2, na.rm = TRUE))
    need <- if (shap) 5 else 3
    if (any(n < need)) {
      return(fail(sprintf("This method needs at least %d samples per group; '%s' has %d and '%s' has %d.", need, g1, n[1], g2, n[2])))
    }

    withProgress(message = "Finding indicator taxa...", value = 0.3, {
      run <- if (shap) run_shap_analysis else run_indval_analysis
      res <- tryCatch(
        run(final_physeq(), input$indicator_var, g1, g2,
          top_n = input$top_n_taxa, font_size = input$indicator_font_size),
        error = function(e) fail(paste("Analysis failed:", conditionMessage(e)))
      )
      if (is.list(res)) indicator_results(c(res, list(method = if (shap) "shap" else "indval")))
    })
  })

  output$indicator_note <- renderUI({
    res <- indicator_results()
    req(res)
    if (res$method == "indval") {
      txt <- sprintf("%d of %d taxa are significant indicators after Benjamini-Hochberg correction (9,999 permutations, seed 123, %d samples).",
        res$significant, nrow(res$table), res$n)
      if (res$significant == 0) txt <- paste(txt, "The taxa shown are the strongest candidates, not evidence of a difference.")
      if (res$significant == 0 && !res$powered) txt <- paste(txt, "With this few samples, no single taxon could reach significance after correction, however strong its association.")
      return(div(class = paste("ui message", if (res$significant) "info" else "warning"), txt))
    }
    acc <- res$cv$accuracy
    weak <- acc < 0.7
    div(
      class = paste("ui message", if (weak) "warning" else "info"),
      div(class = "header", sprintf("Exploratory: cross-validated accuracy %.0f%% (50%% is guessing)", 100 * acc)),
      if (weak) "The model does not reliably tell these groups apart, so do not interpret the taxa below as indicators."
      else "These taxa drive the model's predictions. That is not a significance test; confirm them with IndVal.",
      sprintf(" (%d samples, %d-fold, %d repeats)", res$n, res$cv$folds, res$cv$repeats)
    )
  })

  # Indicator plot
  output$indicator_plot <- renderPlot({
    if (!analysis_ready() || is.null(final_physeq())) {
      return(NULL)
    }
    results <- indicator_results()
    req(results$plot)
    apply_palette(results$plot, input$palette)
  })

  # Indicator table
  output$indicator_table <- DT::renderDataTable({
    results <- indicator_results()
    req(results$table)
    df <- results$table
    num <- names(df)[vapply(df, is.numeric, logical(1))]
    DT::formatSignif(DT::datatable(df, rownames = FALSE), num, 3)
  })

  # Ensure UI elements render even when tab is hidden
  outputOptions(output, "indicator_variable_selector", suspendWhenHidden = FALSE)
  outputOptions(output, "indicator_group1_selector", suspendWhenHidden = FALSE)
  outputOptions(output, "indicator_group2_selector", suspendWhenHidden = FALSE)

  # Suspend plot rendering when hidden (only render when tab is active)
  outputOptions(output, "indicator_plot", suspendWhenHidden = TRUE)

  # Download indicator species plot as PDF
  output$download_indicator_plot <- downloadHandler(
    filename = function() paste0("indicator_species_", Sys.Date(), ".pdf"),
    content = function(file) {
      tryCatch(
        {
          results <- indicator_results()
          req(results$plot)
          save_plot_pdf(file, apply_palette(results$plot, input$palette))
        },
        error = function(e) {
          showNotification(paste("Download failed:", e$message), type = "error")
        }
      )
    }
  )

  # Download indicator species table as CSV
  output$download_indicator_table <- downloadHandler(
    filename = function() paste0("indicator_species_table_", Sys.Date(), ".csv"),
    content = function(file) {
      tryCatch(
        {
          results <- indicator_results()
          req(results$table)
          utils::write.csv(results$table, file, row.names = FALSE)
        },
        error = function(e) {
          showNotification(paste("Download failed:", e$message), type = "error")
        }
      )
    }
  )
  outputOptions(output, "indicator_table", suspendWhenHidden = TRUE)
}
