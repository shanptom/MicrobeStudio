library(phyloseq)
library(ggplot2)
library(vegan)
library(ranacapa)
library(phylosmith)
library(microeco)
library(file2meco)
library(GUniFrac)
library(RColorBrewer)
library(ggalluvial)
library(dplyr)
library(ggcor)
library(ggpubr)
library(DT)
library(ggrepel)
# library(plotly) # Commented out as we're using static ggplot2 plots

# Source telemetry configuration
source("src/telemetry_config.R", local = TRUE)

# Source all server modules
source("src/modules/data_upload_server.R", local = TRUE)
source("src/modules/filter_server.R", local = TRUE)
source("src/modules/rarefaction_server.R", local = TRUE)
source("src/modules/abundance_server.R", local = TRUE)
source("src/modules/alpha_diversity_server.R", local = TRUE)
source("src/modules/beta_diversity_server.R", local = TRUE)
source("src/modules/dendrogram_server.R", local = TRUE)
source("src/modules/metadata_server.R", local = TRUE)
source("src/modules/regression_server.R", local = TRUE)
source("src/modules/indicator_server.R", local = TRUE)

# NULL unless the operator enabled telemetry (MICROBESTUDIO_TELEMETRY=1)
telemetry <- initialize_telemetry()

server <- function(input, output, session) {
  # Before consent only an anonymous daily total is kept. The telemetry session
  # starts when the user agrees (see the data_consent handler below).
  count_visit(telemetry)

  # End telemetry session on disconnect (calculate session duration)
  session$onSessionEnded(function() {
    end_telemetry_session(telemetry, session)
  })

  # Track tab navigation (usage patterns)
  observeEvent(input$current_tab, {
    req(input$current_tab)
    log_tab_view(telemetry, session, input$current_tab)
  })
  # ============================================================
  # DATA CONSENT MODAL
  # ============================================================
  data_consent_given <- reactiveVal(FALSE)

  # Show consent modal when user tries to access upload tab without consent
  observeEvent(input$request_consent, {
    if (!data_consent_given()) {
      session$sendCustomMessage("showConsentModal", list())
    }
  })

  # Handle consent response
  observeEvent(input$data_consent, {
    if (isTRUE(input$data_consent)) {
      data_consent_given(TRUE)
      start_telemetry_session(telemetry, session, input$client_info)
      # Now navigate to the upload tab
      session$sendCustomMessage("showTab", "upload")
    }
  })

  # Drop every result of the previous dataset. Modules clear their own results
  # when final_physeq changes.
  reset_analysis <- function() {
    final_physeq(NULL)
    count_physeq(NULL)
    curve_physeq(NULL)
    for (v in names(ordering_rules)) ordering_rules[[v]] <- NULL
    show_tsne(FALSE)
    analysis_ready(FALSE)
    for (tab in analysis_tabs) session$sendCustomMessage("disableTab", tab)
  }

  # Shown after "Delete My Data" reloads the page
  observeEvent(session$clientData$url_search, once = TRUE, {
    if (identical(session$clientData$url_search, "?data_deleted=1")) {
      showNotification("All your data has been deleted from the server.", type = "message", duration = 8)
    }
  })

  # Track uploaded file paths for cleanup
  uploaded_file_paths <- reactiveVal(character(0))

  # Initialize reactive values and variables
  raw_physeq <- reactiveVal() # Raw uploaded data (not processed)
  final_physeq <- reactiveVal() # Filtered/normalized data (ready for analysis)
  count_physeq <- reactiveVal() # Integer counts behind final_physeq (rarefied, or filtered raw) for count-based methods
  curve_physeq <- reactiveVal() # Filtered counts before any normalization, for rarefaction curves
  ordering_rules <- reactiveValues()
  reactiveValues_envfit <- reactiveValues(transenv = NULL)
  selected_analysis <- reactiveVal(NULL)
  show_tsne <- reactiveVal(FALSE)
  analysis_ready <- reactiveVal(FALSE)

  # Define analysis tabs
  analysis_tabs <- c(
    "filter", "rarefaction", "abundance", "alpha",
    "dendrogram", "ordination", "permanova", "metadata", "regression", "indicator"
  )

  # Initially disable all analysis tabs
  observe({
    for (tab in analysis_tabs) {
      session$sendCustomMessage("disableTab", tab)
    }
  })

  # Enable analysis tabs when ready
  observe({
    if (analysis_ready()) {
      for (tab in analysis_tabs) {
        session$sendCustomMessage("enableTab", tab)
      }
    }
  })

  # ============================================================
  # TRACK UPLOADED FILES FOR CLEANUP
  # ============================================================
  # Collect file paths whenever a file input changes
  observe({
    paths <- character(0)
    for (id in c("asv", "tax", "meta", "phylo", "biom")) {
      file_info <- input[[id]]
      if (!is.null(file_info) && !is.null(file_info$datapath)) {
        paths <- c(paths, file_info$datapath)
      }
    }
    if (length(paths) > 0) {
      uploaded_file_paths(unique(c(uploaded_file_paths(), paths)))
    }
  })

  # ============================================================
  # DELETE MY DATA
  # ============================================================
  observeEvent(input$delete_my_data, {
    # Ending the session is the only way to drop everything: results are also held
    # inside cached plots and tables. The reload does that, and the session-end
    # handler below deletes the uploaded files.
    raw_physeq(NULL)
    reset_analysis()
    session$sendCustomMessage("reloadAfterDelete", list())
  })

  # ============================================================
  # AUTO-CLEANUP ON SESSION END
  # ============================================================
  session$onSessionEnded(function() {
    # Delete any remaining uploaded temp files
    paths <- isolate(uploaded_file_paths())
    for (p in paths) {
      if (file.exists(p)) {
        unlink(p)
      }
      parent_dir <- dirname(p)
      if (dir.exists(parent_dir) && length(list.files(parent_dir)) == 0) {
        unlink(parent_dir, recursive = TRUE)
      }
    }
  })

  # Call module servers (pass telemetry for consistent logging)
  data_upload_server(input, output, session, raw_physeq, ordering_rules, analysis_tabs, analysis_ready, telemetry, reset_analysis)
  filter_server(input, output, session, raw_physeq, final_physeq, ordering_rules, analysis_ready, telemetry, count_physeq, curve_physeq)
  rarefaction_server(input, output, session, final_physeq, analysis_ready, curve_physeq)
  abundance_server(input, output, session, final_physeq, ordering_rules, analysis_ready)
  alpha_diversity_server(input, output, session, final_physeq, analysis_ready, count_physeq)
  beta_diversity_server(input, output, session, final_physeq, show_tsne, analysis_ready, telemetry, count_physeq)
  dendrogram_server(input, output, session, final_physeq, analysis_ready, count_physeq)
  metadata_server(input, output, session, final_physeq, reactiveValues_envfit, selected_analysis, analysis_ready, telemetry)
  regression_server(input, output, session, final_physeq, analysis_ready)
  indicator_server(input, output, session, final_physeq, analysis_ready)
}
