# Filter Module Server
# Handles taxonomic filtering and normalization

filter_server <- function(input, output, session, raw_physeq, final_physeq, ordering_rules, analysis_ready, telemetry = NULL, count_physeq = NULL, curve_physeq = NULL) {
  # Taxa filter UI - based on raw uploaded data
  output$taxa_filters <- renderUI({
    req(raw_physeq())
    ps <- raw_physeq()

    if (is.null(ps)) {
      return(div(class = "ui warning message", p("Waiting for data to load...")))
    }

    ranks <- colnames(tax_table(ps))

    tagList(
      lapply(ranks, function(rank) {
        div(
          class = "field",
          tags$label(paste("Exclude", rank, "(comma-separated):")),
          textInput(paste0("filter_", rank), NULL, "", width = "100%")
        )
      })
    )
  })

  # Ensure the UI output is never suspended
  outputOptions(output, "taxa_filters", suspendWhenHidden = FALSE)

  # Apply filter button - filters raw data and updates raw_physeq
  observeEvent(input$apply_filter, {
    if (!is.null(telemetry)) {
      log_tool_usage(telemetry, session, "filter_apply")
    }
    req(raw_physeq())
    ps <- raw_physeq()
    taxdf <- as.data.frame(tax_table(ps))
    ranks <- colnames(taxdf)
    filters <- lapply(stats::setNames(ranks, ranks), function(r) input[[paste0("filter_", r)]])
    found <- match_excluded_taxa(taxdf, filters)
    to_remove <- found$remove

    if (length(found$unmatched)) {
      showNotification(paste("No taxa matched:", paste(found$unmatched, collapse = ", ")),
        type = "warning", duration = 12)
    }
    if (all(to_remove)) {
      showNotification("These filters would remove every taxon, so nothing was changed.", type = "error", duration = 10)
      return()
    }

    # Apply filtering to raw data
    ps <- prune_taxa(!to_remove, ps)
    df <- as.data.frame(sample_data(ps))
    for (var in colnames(df)) {
      if (is.character(df[[var]]) || is.factor(df[[var]])) ordering_rules[[var]] <- unique(df[[var]])
    }
    ordering_rules$Sample <- sample_names(ps)

    # Update raw_physeq with filtered data (not final yet - still needs normalization)
    # Keep a record with the data: the filter boxes are cleared after each use
    attr(ps, "applied_filters") <- c(
      attr(raw_physeq(), "applied_filters"),
      if (any(to_remove)) Filter(function(x) !is.null(x) && nzchar(x), filters)
    )
    raw_physeq(ps)

    showNotification(
      sprintf("Filtering removed %d of %d taxa.", sum(to_remove), length(to_remove)),
      type = if (any(to_remove)) "message" else "warning", duration = 8
    )
    if (any(sample_sums(ps) == 0)) {
      showNotification("Some samples have no reads left. They will be left out of the analysis.", type = "warning")
    }
  })

  # Go to analysis button - creates final_physeq from raw_physeq
  observeEvent(input$go_analysis, {
    req(raw_physeq())

    method <- if (is.null(input$normalization)) "tss" else input$normalization
    counts <- raw_physeq()
    res <- tryCatch(normalize_ps(counts, method), error = function(e) {
      showNotification(paste("Normalization failed:", e$message), type = "error", duration = 12)
      NULL
    })
    if (is.null(res)) return()
    ps <- res$ps
    if (length(res$dropped)) {
      showNotification(paste("Left out samples without reads:", paste(res$dropped, collapse = ", ")),
        type = "warning", duration = 12)
      counts <- prune_samples(!sample_names(counts) %in% res$dropped, counts)
    }

    if (method == "tss") {
      showNotification("Normalized to relative abundance (TSS).", type = "message")
    } else if (method == "rarefy") {
      showNotification(sprintf("Rarefied to %s reads per sample.", format(min(sample_sums(ps)), big.mark = ",")), type = "message")
    } else {
      fold <- max(sample_sums(ps)) / min(sample_sums(ps))
      if (fold >= 1.5) {
        showNotification(sprintf("Not normalized: sequencing depth varies %.1f-fold between samples and will affect distances and clustering.", fold),
          type = "warning", duration = 15)
      }
    }

    # Integer counts for richness estimators, and un-normalized counts for curves
    if (!is.null(count_physeq)) count_physeq(if (method == "rarefy") ps else counts)
    if (!is.null(curve_physeq)) curve_physeq(counts)

    # Create final_physeq (this triggers all analysis plots)
    final_physeq(ps)

    # Enable all analysis tabs now that data is finalized
    analysis_tabs <- c(
      "rarefaction", "abundance", "alpha", "dendrogram",
      "ordination", "metadata", "regression", "indicator"
    )
    for (tab in analysis_tabs) {
      session$sendCustomMessage("enableTab", tab)
    }

    # Set analysis ready flag and switch to rarefaction tab
    analysis_ready(TRUE)
    session$sendCustomMessage("showTab", "rarefaction")
  })

  # Filter status display - rich data summary
  output$filter_status <- renderUI({
    req(raw_physeq())
    ps <- raw_physeq()
    df <- as.data.frame(sample_data(ps))
    lib_sizes <- sample_sums(ps)
    cat_cols <- names(df)[sapply(df, function(x) is.character(x) || is.factor(x))]
    num_cols <- names(df)[sapply(df, is.numeric)]
    tax_ranks <- colnames(tax_table(ps))

    div(
      class = "ui mini statistics",
      style = "flex-wrap: wrap;",
      div(
        class = "statistic",
        div(class = "value", nsamples(ps)),
        div(class = "label", "Samples")
      ),
      div(
        class = "statistic",
        div(class = "value", ntaxa(ps)),
        div(class = "label", "ASVs / OTUs")
      ),
      div(
        class = "statistic",
        div(class = "value", length(tax_ranks)),
        div(class = "label", paste("Ranks (", paste(tax_ranks[c(1, length(tax_ranks))], collapse = " \u2192 "), ")"))
      ),
      div(
        class = "statistic",
        div(class = "value", length(cat_cols)),
        div(class = "label", "Grouping Vars")
      ),
      div(
        class = "statistic",
        div(class = "value", length(num_cols)),
        div(class = "label", "Numeric Vars")
      ),
      div(
        class = "ui mini message", style = "width: 100%; margin-top: 0.5rem;",
        tags$strong("Library sizes: "),
        sprintf(
          "min = %s, median = %s, max = %s",
          format(min(lib_sizes), big.mark = ","),
          format(median(lib_sizes), big.mark = ","),
          format(max(lib_sizes), big.mark = ",")
        )
      )
    )
  })

  # Download filtered phyloseq as .rds
  output$download_phyloseq <- downloadHandler(
    filename = function() paste0("filtered_phyloseq_", Sys.Date(), ".rds"),
    content = function(file) {
      tryCatch(
        {
          req(raw_physeq())
          obj <- raw_physeq()
          attr(obj, "microbestudio_provenance") <- make_provenance(list(
            export = "filtered phyloseq (before normalization)",
            n_samples = nsamples(obj), n_taxa = ntaxa(obj),
            excluded_taxa_filters = attr(obj, "applied_filters")
          ))
          saveRDS(obj, file)
        },
        error = function(e) {
          showNotification(paste("Download failed:", e$message), type = "error")
        }
      )
    }
  )
}
