library(xgboost)
library(SHAPforxgboost)
library(Matrix)
library(ggplot2)
library(tidyr)
library(dplyr)

# Genus level when available, otherwise the most detailed rank in the data
glom_for_indicators <- function(ps) {
  ranks <- rank_names(ps)
  rank <- if ("Genus" %in% ranks) "Genus" else tail(ranks, 1)
  out <- tax_glom(ps, taxrank = rank, NArm = FALSE)
  attr(out, "rank") <- rank
  out
}

# IndVal test between two groups, with a plot of the top taxa
run_indval_analysis <- function(ps, variable, group1, group2, top_n = 10, font_size = 10, seed = 123) {
  g <- as.character(sample_data(ps)[[variable]])
  ps <- prune_samples(!is.na(g) & g %in% c(group1, group2), ps)
  ps <- glom_for_indicators(ps)
  rank <- attr(ps, "rank")
  m <- as(otu_table(ps), "matrix")
  if (!taxa_are_rows(ps)) m <- t(m)
  # Abundances must be comparable between samples whatever normalization was chosen
  # Taxa seen in fewer than 3 samples cannot be indicators; testing them only
  # makes the correction harsher. This rule does not look at the groups.
  keep <- rowSums(m > 0) >= 3
  if (!any(keep)) stop("No taxon occurs in at least 3 of the selected samples.")
  grp <- as.character(sample_data(ps)[[variable]])
  res <- indval(tss_counts(m)[keep, , drop = FALSE], grp, seed = seed)
  name <- as(tax_table(ps), "matrix")[res$ID, rank]
  res <- cbind(Taxon = ifelse(is.na(name) | name == "", res$ID, name), res)

  top <- head(res, top_n)
  top$label <- factor(make.unique(top$Taxon), levels = rev(make.unique(top$Taxon)))
  top$Evidence <- factor(ifelse(top$p.adjusted <= 0.05, "Adjusted p <= 0.05", "Not significant"),
    levels = c("Adjusted p <= 0.05", "Not significant"))
  p <- ggplot(top, aes(x = IndVal, y = label, colour = Group)) +
    geom_segment(aes(x = 0, xend = IndVal, yend = label), linewidth = 0.8) +
    geom_point(aes(shape = Evidence), size = 4) +
    scale_shape_manual(values = c("Adjusted p <= 0.05" = 19, "Not significant" = 1), drop = FALSE) +
    scale_x_continuous(limits = c(0, 1)) +
    labs(x = "Indicator value (1 = found in every sample of its group and nowhere else)", y = NULL, colour = "Indicates") +
    theme_minimal() + theme(text = element_text(size = font_size + 2))
  list(plot = p, table = res, n = nsamples(ps), significant = sum(res$p.adjusted <= 0.05),
    powered = indval_has_power(sum(grp == group1), sum(grp == group2), nrow(res)))
}

run_shap_analysis <- function(phyloseq_obj, variable, group1, group2 = NULL, top_n = 10, font_size = 10, seed = 123) {
  # Fixed seed: xgboost subsampling is stochastic, so results must be reproducible
  set.seed(seed)
  
  # Ensure the phyloseq object has the specified variable
  if(!variable %in% colnames(sample_data(phyloseq_obj))) {
    stop("Selected variable not found in phyloseq metadata.")
  }
  
  ps_filtered <- glom_for_indicators(phyloseq_obj)
  rank <- attr(ps_filtered, "rank")
  # Relative abundance, so the model cannot learn sequencing depth
  ps_filtered <- transform_sample_counts(ps_filtered, function(x) x / sum(x))
  
  # Transpose OTU table
  asv_counts <- as.data.frame(t(otu_table(ps_filtered)))
  feature_cols <- colnames(asv_counts)  # taxa IDs, whatever naming scheme the data uses
  asv_counts$SampleID <- rownames(asv_counts)
  
  # Extract metadata
  meta <- data.frame(sample_data(ps_filtered), check.names = FALSE)
  meta$SampleID <- rownames(meta)
  
  # Merge
  df <- base::merge(asv_counts, meta, by = "SampleID")
  
  # Restrict to the two compared groups when Group 2 is given
  # (otherwise Group 1 is compared against all remaining samples)
  if (!is.null(group2) && nzchar(group2)) {
    df <- df[df[[variable]] %in% c(group1, group2), , drop = FALSE]
  }

  # Create binary label
  df$binary_label <- ifelse(df[[variable]] == group1, 1, 0)
  
  # Create feature matrix (X) and target vector (y)
  X <- df[, feature_cols, drop = FALSE]
  y <- df$binary_label
  
  # Check for at least two classes
  if (length(unique(y)) < 2) {
    stop("The selected variable must have at least two unique groups for comparison.")
  }
  
  # Convert to matrix for xgboost
  # Dense on purpose: in a sparse matrix XGBoost treats zeros as missing, which
  # would not match the dense matrix the SHAP values are computed from
  X_mat <- as.matrix(X)
  dtrain <- xgb.DMatrix(data = X_mat, label = y)
  
  params <- classifier_params(y)

  # How well does this kind of model predict samples it has not seen?
  cv <- cv_classifier(as.matrix(X), y, seed = seed)
  set.seed(seed)

  # Train model
  xgb_model <- xgb.train(
    params = params,
    data = dtrain,
    nrounds = 100,
    verbose = 0
  )
  
  # Get SHAP values
  shap_result <- shap.values(xgb_model = xgb_model, X_train = as.matrix(X))
  
  # Prepare data for plotting
  shap_long <- shap.prep(shap_contrib = shap_result$shap_score, X_train = as.matrix(X))
  
  # Create summary plot
  shap_plot <- shap.plot.summary.wrap2(shap_score = shap_result$shap_score, X = X, top_n = top_n)
  
  # Get the ASV IDs from the plot data
  plot_asvs <- as.character(unique(shap_plot$data$variable))
  
  # Get the taxonomy table from the phyloseq object
  tax_table_df <- as.data.frame(tax_table(ps_filtered))
  tax_table_df$ASV_ID <- rownames(tax_table_df)
  
  # Filter for the ASVs in the plot
  plot_taxa_info <- tax_table_df[tax_table_df$ASV_ID %in% plot_asvs, ]
  
  # Create the new labels (Genus or ASV ID if Genus is NA)
  plot_taxa_info$DisplayLabel <- ifelse(
    is.na(plot_taxa_info[[rank]]) | plot_taxa_info[[rank]] == "",
    plot_taxa_info$ASV_ID,
    plot_taxa_info[[rank]]
  )
  
  # Create a named vector for the labels argument
  new_labels <- setNames(plot_taxa_info$DisplayLabel, plot_taxa_info$ASV_ID)
  
  # Apply the new labels and font size to the plot
  shap_plot <- shap_plot +
    # The axes are flipped, so taxa are on x. Keep the strongest taxon at the top.
    scale_x_discrete(limits = rev(levels(shap_plot$data$variable)), labels = new_labels) +
    theme(text = element_text(size = font_size))
  
  # Get top taxa data for the table and add Genus name
  top_taxa_data <- as.data.frame(shap_long) %>%
    filter(variable %in% plot_asvs)
  
  # Add Genus information to the table
  top_taxa_data <- top_taxa_data %>%
    left_join(select(plot_taxa_info, ASV_ID, DisplayLabel), by = c("variable" = "ASV_ID")) %>%
    rename(Taxon = DisplayLabel)
  
  # Return both the plot and the data table
  return(list(plot = shap_plot, table = top_taxa_data, cv = cv, n = length(y)))
}
