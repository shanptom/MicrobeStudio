# Taxon filtering and depth checks. Base R only.

#' Which taxa match the user's exclusion lists?
#'
#' Matching ignores case, surrounding spaces and rank prefixes, so "chloroplast"
#' matches "Chloroplast" and "o__Chloroplast".
#'
#' @param taxdf   data.frame of taxonomy, one column per rank
#' @param filters named list: rank -> comma-separated names to exclude
#' @return list(remove = logical per taxon, unmatched = terms that matched nothing)
match_excluded_taxa <- function(taxdf, filters) {
  clean <- function(x) tolower(sub("^[A-Za-z]_+", "", trimws(as.character(x))))
  remove <- rep(FALSE, nrow(taxdf))
  unmatched <- character(0)
  for (rank in intersect(names(filters), colnames(taxdf))) {
    txt <- filters[[rank]]
    if (is.null(txt) || !length(txt) || is.na(txt) || !nzchar(trimws(txt))) next
    terms <- trimws(strsplit(txt, ",", fixed = TRUE)[[1]])
    terms <- terms[nzchar(terms)]
    vals <- clean(taxdf[[rank]])
    hit <- clean(terms) %in% vals
    unmatched <- c(unmatched, sprintf("%s (%s)", terms[!hit], rank))
    remove <- remove | vals %in% clean(terms)
  }
  list(remove = remove, unmatched = unmatched)
}

# Distances that still respond to sequencing depth after TSS: deeper samples
# detect more rare taxa, and these measures count every taxon found. In
# simulations with no true difference, all four gave false positives every time.
depth_sensitive_distances <- c("jaccard", "unifrac", "canberra", "binomial")

#' Warn when sequencing depth can explain a difference between samples or groups.
#'
#' @param lib   reads per sample, before TSS
#' @param group optional grouping vector, same order; NULL compares samples
#' @param ratio smallest fold difference worth a warning
#' @return a message, or NULL when depths are comparable
depth_warning <- function(lib, group = NULL, ratio = 1.5) {
  med <- if (is.null(group)) lib else tapply(lib, as.character(group), stats::median)
  if (length(med) < 2 || anyNA(med) || min(med) <= 0) return(NULL)
  fold <- max(med) / min(med)
  if (fold < ratio) return(NULL)
  if (is.null(group)) {
    return(sprintf("Sequencing depth varies %.1f-fold between samples and affects this result. To remove that effect, choose Rarefy on the Filter tab.", fold))
  }
  sprintf(paste0("Sequencing depth differs %.1f-fold between groups (median reads: %s highest, %s lowest), ",
                 "so a difference here may come from depth, not biology. To remove that effect, choose Rarefy on the Filter tab."),
          fold, names(which.max(med)), names(which.min(med)))
}
