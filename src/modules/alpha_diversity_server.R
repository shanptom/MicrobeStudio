alpha_diversity_server <- function(input, output, session, final_physeq, analysis_ready, count_physeq = NULL) {
  # Count-based richness estimators (Observed, Chao1, ACE, Fisher) are only valid
  # on integer counts. If the analysis data were normalised (TSS), fall back to the
  # stored counts instead of silently computing richness on proportions.
  alpha_src <- reactive({
    ps <- final_physeq()
    req(ps)
    src <- richness_source(as(otu_table(ps), "matrix"),
      if (!is.null(count_physeq) && !is.null(count_physeq())) as(otu_table(count_physeq()), "matrix") else NULL)
    list(ps = if (src == "counts") count_physeq() else ps, source = src)
  })
  alpha_ps <- function() alpha_src()$ps

  # Richness estimators count rare taxa, so they need reads and depend on depth
  richness_idx <- c("Observed", "Chao1", "ACE", "Fisher")
  need_counts <- function() {
    validate(need(alpha_src()$source != "none" || !any(input$alpha_index %in% richness_idx),
      "Observed, Chao1, ACE and Fisher need raw read counts, but the uploaded data are already normalized."))
  }

  # Group selector
  output$alpha_group_selector <- renderUI({
    req(final_physeq())
    df <- as.data.frame(sample_data(final_physeq()))
    categorical_cols <- names(df)[sapply(df, function(x) is.character(x) || is.factor(x))]
    selectInput("alpha_group", "Group by:",
      choices = c("None", categorical_cols),
      selected = "None"
    )
  })

  # Order selector
  output$alpha_order_selector <- renderUI({
    req(final_physeq(), input$alpha_group)
    if (!is.null(input$alpha_group) && input$alpha_group != "None") {
      df <- as.data.frame(sample_data(final_physeq()))
      choices <- unique(df[[input$alpha_group]])
      selectizeInput("alpha_order", "Custom Order (drag to reorder):",
        choices = choices, selected = choices, multiple = TRUE,
        options = list(plugins = list("drag_drop"))
      )
    } else {
      choices <- sample_names(final_physeq())
      selectizeInput("alpha_order", "Custom Sample Order (drag to reorder):",
        choices = choices, selected = choices, multiple = TRUE,
        options = list(plugins = list("drag_drop"))
      )
    }
  })

  # Color selector
  output$alpha_colour_selector <- renderUI({
    req(final_physeq())
    df <- as.data.frame(sample_data(final_physeq()))
    categorical_cols <- names(df)[sapply(df, function(x) is.character(x) || is.factor(x))]
    selectInput("alpha_colour", "Colour",
      choices = c("None", categorical_cols),
      selected = "None"
    )
  })

  # Alpha diversity plot output wrapper
  output$alpha_plot_output <- renderUI({
    plotOutput("alphaPlot", width = "1200px", height = "755px")
  })

  # Alpha diversity plot
  alpha_plot_obj <- reactive({
    req(analysis_ready(), final_physeq())
    # Do not require flip checkbox to be TRUE; only ensure inputs exist
    req(input$alpha_index, input$alpha_beta_label_size)

    validate(need(length(input$alpha_index) > 0, "Please select at least one diversity index."))
    need_counts()

    tryCatch(
      {
        scale_type <- if (isTRUE(input$flip_alpha)) "free_x" else "free"

        # Base plot
        if (!is.null(input$alpha_group) && input$alpha_group != "None") {
          p <- plot_richness(
            alpha_ps(),
            x = input$alpha_group,
            measures = input$alpha_index,
            scales = scale_type
          ) + geom_point(size = 5, alpha = 0.7) + theme_minimal() + theme(plot.margin = margin(0, 0, 0, 0))
        } else {
          p <- plot_richness(
            alpha_ps(),
            measures = input$alpha_index,
            scales = scale_type
          ) + geom_point(size = 5, alpha = 0.7) + theme_minimal() + theme(plot.margin = margin(0, 0, 0, 0))
        }

        # Apply color only if valid
        if (!is.null(input$alpha_colour) && input$alpha_colour != "None") {
          p <- p + aes_string(color = input$alpha_colour)
        }

        # Reorder if custom order given
        if (!is.null(input$alpha_order) && length(input$alpha_order) > 0) {
          if (!is.null(input$alpha_group) && input$alpha_group != "None" && input$alpha_group %in% colnames(p$data)) {
            p$data[[input$alpha_group]] <- factor(p$data[[input$alpha_group]], levels = input$alpha_order)
          } else if ("samples" %in% colnames(p$data)) {
            p$data$samples <- factor(p$data$samples, levels = input$alpha_order)
          }
        }

        if (isTRUE(input$flip_alpha)) {
          p <- p + coord_flip()
        }

        p +
          theme(
            axis.text = element_text(size = input$alpha_beta_label_size),
            axis.title = element_text(size = input$alpha_beta_label_size),
            legend.text = element_text(size = input$alpha_beta_label_size),
            legend.title = element_text(size = input$alpha_beta_label_size),
            strip.text = element_text(size = input$alpha_beta_label_size)
          )
      },
      error = function(e) validate(need(FALSE, paste("Error:", e$message)))
    )
  })
  output$alphaPlot <- renderPlot(width = 1200, height = 755, apply_palette(alpha_plot_obj(), input$palette))

  # Kruskal-Wallis statistical test for alpha diversity
  output$alpha_stats <- renderUI({
    if (!analysis_ready() || is.null(final_physeq())) {
      return(NULL)
    }
    req(input$alpha_index)
    if (is.null(input$alpha_group) || input$alpha_group == "None") {
      return(NULL)
    }

    tryCatch(
      {
        need_counts()
        ps <- alpha_ps()
        rich <- estimate_richness(ps, measures = input$alpha_index)
        meta <- as.data.frame(sample_data(ps))
        group_var <- meta[[input$alpha_group]]

        if (length(unique(group_var)) < 2) {
          return(NULL)
        }

        results <- lapply(input$alpha_index, function(idx) {
          if (!idx %in% colnames(rich)) {
            return(NULL)
          }
          test <- kruskal.test(rich[[idx]] ~ factor(group_var))
          sig <- if (test$p.value <= 0.001) "***" else if (test$p.value <= 0.01) "**" else if (test$p.value <= 0.05) "*" else ""
          sprintf(
            "%s: \u03C7\u00B2 = %.2f, df = %d, p = %.4f %s",
            idx, test$statistic, test$parameter, test$p.value, sig
          )
        })

        results <- Filter(Negate(is.null), results)
        if (length(results) == 0) {
          return(NULL)
        }

        div(
          class = "ui info message",
          div(class = "header", "Kruskal-Wallis Test"),
          tags$small("Non-parametric test for differences between groups"),
          tags$ul(lapply(results, function(r) tags$li(r))),
          if (any(input$alpha_index %in% richness_idx)) tags$strong(depth_warning(sample_sums(ps), group_var))
        )
      },
      error = function(e) NULL
    )
  })

  # Ensure UI elements render even when tab is hidden
  outputOptions(output, "alpha_group_selector", suspendWhenHidden = FALSE)
  outputOptions(output, "alpha_order_selector", suspendWhenHidden = FALSE)
  outputOptions(output, "alpha_colour_selector", suspendWhenHidden = FALSE)
  outputOptions(output, "alpha_stats", suspendWhenHidden = FALSE)

  # Allow plot rendering even when tab is hidden (to ensure it renders when tab becomes active)
  outputOptions(output, "alphaPlot", suspendWhenHidden = FALSE)
  outputOptions(output, "alpha_plot_output", suspendWhenHidden = FALSE)

  # Download alpha diversity plot as PDF
  output$download_alpha_plot <- downloadHandler(
    filename = function() paste0("alpha_diversity_", Sys.Date(), ".pdf"),
    content = function(file) {
      tryCatch(
        {
          save_plot_pdf(file, apply_palette(alpha_plot_obj(), input$palette), width = 12)
        },
        error = function(e) {
          showNotification(paste("Download failed:", e$message), type = "error")
        }
      )
    }
  )

  # Download alpha diversity table as CSV
  output$download_alpha_table <- downloadHandler(
    filename = function() paste0("alpha_diversity_table_", Sys.Date(), ".csv"),
    content = function(file) {
      tryCatch(
        {
          req(final_physeq(), input$alpha_index)
          need_counts()
          rich <- estimate_richness(alpha_ps(), measures = input$alpha_index)
          rich$SampleID <- rownames(rich)
          utils::write.csv(rich, file, row.names = FALSE)
        },
        error = function(e) {
          showNotification(paste("Download failed:", e$message), type = "error")
        }
      )
    }
  )
}
