# Metadata Analysis Module Server
# Handles RDA, correlation analysis, and Mantel tests

metadata_server <- function(input, output, session, final_physeq, reactiveValues_envfit, selected_analysis, analysis_ready, telemetry = NULL) {
  # Numeric column selector
  output$numeric_column_selector_ui <- renderUI({
    req(final_physeq())
    df <- as.data.frame(sample_data(final_physeq()))
    numeric_cols <- names(df)[sapply(df, is.numeric)]
    selectInput("numeric_cols", "Select numeric metadata columns:",
      choices = numeric_cols, multiple = TRUE
    )
  })

  # Results belong to one dataset; clear them when it changes
  mantel_plot_obj <- reactiveVal(NULL)
  observeEvent(final_physeq(), ignoreNULL = FALSE, {
    reactiveValues_envfit$transenv <- NULL
    selected_analysis(NULL)
    mantel_plot_obj(NULL)
  })

  # Create trans_env object
  observeEvent(input$create_transenv, {
    if (!is.null(telemetry)) {
      log_tool_usage(telemetry, session, "metadata_create_transenv")
    }
    req(final_physeq())
    if (length(input$numeric_cols) == 0) {
      showNotification("Select at least one numeric metadata column first.", type = "warning")
      return()
    }

    withProgress(message = "Creating trans_env object", value = 0.1, {
      tryCatch({
        incProgress(0.1, detail = "Preparing abundance data")
        dataset <- phyloseq2meco(final_physeq())
        dataset$tidy_dataset()
        dataset$cal_abund()
        incProgress(0.3, detail = "Calculating distances")
        dataset$cal_betadiv()
        incProgress(0.3, detail = "Adding metadata")
        selected_indices <- which(sample_variables(final_physeq()) %in% input$numeric_cols)
        reactiveValues_envfit$transenv <- trans_env$new(dataset = dataset, env_cols = selected_indices)
      }, error = function(e) {
        showNotification(paste("Could not create the trans_env object:", conditionMessage(e)), type = "error", duration = 12)
      })
    })
  })

  output$transenv_display <- renderPrint({
    req(reactiveValues_envfit$transenv)
  })

  # Mantel by taxa: the two most abundant are preselected
  mantel_default_rank <- function() {
    ranks <- rank_names(final_physeq())
    if ("Phylum" %in% ranks) "Phylum" else ranks[1]
  }
  output$mantel_taxa_selector <- renderUI({
    req(final_physeq(), input$mantel_rank)
    req(input$mantel_rank %in% rank_names(final_physeq()))
    taxa <- taxa_by_abundance(final_physeq(), input$mantel_rank)
    selectizeInput("mantel_taxa", "Taxa (most abundant first, up to 6):",
      choices = taxa, selected = utils::head(taxa, 2), multiple = TRUE,
      options = list(maxItems = 6, plugins = list("remove_button"))
    )
  })

  # Visualization sidebar
  output$visualization_sidebar <- renderUI({
    req(reactiveValues_envfit$transenv)

    sample_meta <- as.data.frame(sample_data(final_physeq()))
    factor_vars <- names(sample_meta)[sapply(sample_meta, function(x) is.factor(x) || is.character(x))]

    tagList(
      h4("Select Analysis"),
      div(
        class = "ui buttons fluid",
        actionButton("run_rda", "RDA", class = "ui primary button"),
        actionButton("run_corr", "Correlation", class = "ui button"),
        actionButton("run_mantel", "Mantel", class = "ui orange button")
      ),

      # RDA controls
      conditionalPanel(
        condition = "output.analysis_mode == 'rda'",
        div(
          class = "ui segment",
          div(
            class = "ui form",
            div(
              class = "field",
              checkboxInput("adjust_arrow_length", "Adjust Arrow Length", TRUE)
            ),
            div(
              class = "field",
              sliderInput("max_perc_env", "Max Percentage of Explained Env Fit (arrows)", min = 0.05, max = 1, value = 0.3, step = 0.05)
            ),
            div(
              class = "field",
              selectInput("rda_color", "Color by:", choices = factor_vars, selected = factor_vars[1] %||% "None")
            ),
            div(
              class = "field",
              selectInput("rda_shape", "Point Shape", choices = factor_vars, selected = factor_vars[1] %||% "None")
            ),
            div(
              class = "field",
              selectInput("rda_label", "Sample Labels:", choices = c("None", names(sample_meta)), selected = "None")
            ),
            div(
              class = "field",
              sliderInput("rda_textsize", "Text Size", value = 6, min = 6, max = 15, step = 1)
            )
          )
        )
      ),

      # Correlation controls
      conditionalPanel(
        condition = "output.analysis_mode == 'corr'",
        div(
          class = "ui segment",
          div(
            class = "ui form",
            div(
              class = "field",
              selectInput("input_method", "Correlation Method", choices = c("pearson", "spearman", "kendall"), selected = "spearman")
            ),
            div(
              class = "field",
              numericInput("input_threshold", "Abundance Threshold", value = 0.001, min = 0.00001, max = 0.9, step = 0.001)
            ),
            div(
              class = "field",
              selectInput("p_type", "P-value Adjustment Type", choices = c("All", "Taxa", "Env"), selected = "All")
            ),
            div(
              class = "field",
              selectInput("group_by", "Group By", choices = c("None", names(sample_meta)), selected = "None")
            ),
            div(
              class = "field",
              sliderInput("corr_text_size", "Text Size", value = 10, min = 7, max = 20, step = 2)
            ),
            div(
              class = "field",
              sliderInput("xtextangle", "Text angle", value = 0, min = 0, max = 90, step = 10)
            )
          )
        )
      ),

      # Mantel controls
      conditionalPanel(
        condition = "output.analysis_mode == 'mantel'",
        div(
          class = "ui segment",
          div(
            class = "ui form",
            div(
              class = "field",
              selectInput("mantel_by", "Compare:", choices = c("Sample groups" = "samples", "Taxa" = "taxa"), selected = "samples")
            ),
            conditionalPanel(
              condition = "input.mantel_by == 'samples'",
              div(
                class = "field",
                selectInput("mantel_group", "Group By:", choices = factor_vars, selected = factor_vars[1] %||% "None")
              )
            ),
            conditionalPanel(
              condition = "input.mantel_by == 'taxa'",
              div(
                class = "field",
                selectInput("mantel_rank", "Taxonomic Rank:", choices = rank_names(final_physeq()), selected = mantel_default_rank())
              ),
              div(class = "field", uiOutput("mantel_taxa_selector"))
            ),
            actionButton("run_mantel_analysis", "Run Mantel Test", class = "ui primary button fluid")
          )
        )
      )
    )
  })

  # Analysis button observers
  observeEvent(input$run_rda, {
    if (!is.null(telemetry)) {
      log_tool_usage(telemetry, session, "metadata_run_rda")
    }
    selected_analysis("rda")
  })

  observeEvent(input$run_corr, {
    if (!is.null(telemetry)) {
      log_tool_usage(telemetry, session, "metadata_run_correlation")
    }
    selected_analysis("corr")
  })

  observeEvent(input$run_mantel, {
    selected_analysis("mantel")
  })

  # Analysis mode output
  output$analysis_mode <- reactive({
    selected_analysis()
  })
  outputOptions(output, "analysis_mode", suspendWhenHidden = FALSE)

  # Ensure UI elements render even when tab is hidden
  outputOptions(output, "numeric_column_selector_ui", suspendWhenHidden = FALSE)
  outputOptions(output, "visualization_sidebar", suspendWhenHidden = FALSE)


  # RDA plot
  rda_plot_obj <- reactive({
    req(selected_analysis() == "rda", input$rda_color, input$rda_textsize)
    req(reactiveValues_envfit$transenv, analysis_ready())

    e1 <- reactiveValues_envfit$transenv

    e1$cal_ordination(
      method = "RDA",
      feature_sel = FALSE
    )

    e1$trans_ordination(
      adjust_arrow_length = input$adjust_arrow_length,
      max_perc_env = input$max_perc_env
    )

    label_input <- if (input$rda_label == "None") NULL else input$rda_label
    shape_input <- if (input$rda_shape == "None") NULL else input$rda_shape

    e1$plot_ordination(
      plot_color = input$rda_color,
      plot_shape = shape_input,
      env_text_size = input$rda_textsize,
      taxa_text_size = input$rda_textsize,
      add_sample_label = label_input,
      point_size = input$rda_textsize
    )
  })
  output$rda_plot <- renderPlot({
    p <- apply_palette(rda_plot_obj(), input$palette)
    print(p)
  })

  # Correlation plot
  corr_plot_obj <- reactive({
    req(reactiveValues_envfit$transenv, analysis_ready())

    e1 <- reactiveValues_envfit$transenv
    group_by <- if (input$group_by == "None") NULL else input$group_by

    e1$cal_cor(
      method = input$input_method,
      add_abund_table = NULL,
      filter_thres = input$input_threshold,
      p_adjust_method = "fdr",
      p_adjust_type = input$p_type,
      by_group = group_by,
      group_use = NULL
    )

    e1$plot_cor(
      xtext_angle = input$xtextangle,
      xtext_size = input$corr_text_size,
      ytext_size = input$corr_text_size
    )
  })
  output$corr_plot <- renderPlot({
    p <- apply_palette(corr_plot_obj(), input$palette)
    print(p)
  })

  # Mantel test
  observeEvent(input$run_mantel_analysis, {
    if (!is.null(telemetry)) {
      log_tool_usage(telemetry, session, "metadata_run_mantel")
    }
    req(final_physeq(), input$numeric_cols)

    dataset <- phyloseq2meco(final_physeq())
    dataset$tidy_dataset()

    by_taxa <- identical(input$mantel_by, "taxa")
    if (by_taxa) {
      group_vals <- input$mantel_taxa
      taxon <- sub("^[a-zA-Z]__", "", dataset$tax_table[[input$mantel_rank]])
    } else {
      group_col <- input$mantel_group
      group_vals <- as.character(unique(stats::na.omit(sample_data(final_physeq())[[group_col]])))
    }
    selected_indices <- which(sample_variables(final_physeq()) %in% input$numeric_cols)

    if (length(selected_indices) < 2) {
      showNotification("Select at least two numeric columns for the Mantel plot.", type = "error")
      return(NULL)
    }
    if (length(group_vals) < (if (by_taxa) 1 else 2)) {
      showNotification(if (by_taxa) "Select at least one taxon." else "You need at least two groups to compare.", type = "error")
      return(NULL)
    }

    # A failed test must show a message, not end the user's session
    withProgress(message = "Running Mantel tests", value = 0, tryCatch({
      mantel_tables <- list()
      too_few <- character(0)

      for (g in group_vals) {
        incProgress(0.9 / length(group_vals), detail = g)
        d <- clone(dataset)
        if (by_taxa) {
          # All samples, only this taxon: does its composition follow the variables?
          d$tax_table <- d$tax_table[taxon == g, , drop = FALSE]
        } else {
          d$sample_table <- d$sample_table[which(d$sample_table[[group_col]] == g), , drop = FALSE]
        }
        d$tidy_dataset() # also drops samples where the taxon is absent
        if (nrow(d$sample_table) < 3) {
          too_few <- c(too_few, g)
          next
        }
        d$cal_betadiv()

        t <- trans_env$new(dataset = d, env_cols = selected_indices)
        t$cal_mantel(use_measure = "bray", partial_mantel = TRUE)

        res <- data.frame(t$res_mantel) # makes column names syntactic
        x <- data.frame(spec = g, env = res$Variables, r = res$Correlation.coefficient, p.value = res$p.adjusted)

        mantel_tables[[g]] <- x
      }

      if (length(too_few)) {
        showNotification(paste("Left out, fewer than 3 samples:", paste(too_few, collapse = ", ")), type = "warning", duration = 12)
      }
      if (!length(mantel_tables)) stop("no group has at least 3 samples.")
      combined_table <- do.call(rbind, mantel_tables)

      # The heatmap shows correlations across all samples, not just the first group
      env_all <- trans_env$new(dataset = dataset, env_cols = selected_indices)$data_env

      mantel_plot_obj(plot_mantel(as.data.frame(env_all), combined_table))
    }, error = function(e) {
      mantel_plot_obj(NULL)
      showNotification(paste("Mantel test failed:", conditionMessage(e)), type = "error", duration = 12)
    }))
  })
  output$mantel_plot <- renderPlot({
    req(mantel_plot_obj())
    p <- apply_palette(mantel_plot_obj(), input$palette)
    print(p)
  })
  outputOptions(output, "mantel_plot", suspendWhenHidden = TRUE)

  # Suspend plot rendering when hidden (only render when tab is active)
  outputOptions(output, "rda_plot", suspendWhenHidden = TRUE)
  outputOptions(output, "corr_plot", suspendWhenHidden = TRUE)

  # Download metadata analysis plot as PDF
  output$download_metadata_plot <- downloadHandler(
    filename = function() {
      mode <- tryCatch(selected_analysis(), error = function(e) "metadata")
      paste0("metadata_", mode, "_", Sys.Date(), ".pdf")
    },
    content = function(file) {
      tryCatch(
        {
          mode <- selected_analysis()
          req(mode)
          save_plot_pdf(file, apply_palette(switch(mode,
            rda = rda_plot_obj(), corr = corr_plot_obj(), mantel = req(mantel_plot_obj())
          ), input$palette))
        },
        error = function(e) {
          showNotification(paste("Download failed:", e$message), type = "error")
        }
      )
    }
  )
}
