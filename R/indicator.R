# Indicator taxa (IndVal) and validation of the exploratory XGBoost model.

#' Group-size-corrected indicator value (Dufrene & Legendre 1997; IndVal.g).
#'
#' Specificity A = mean abundance in the group / sum of group means.
#' Fidelity B = share of the group's samples containing the taxon.
#' The statistic is sqrt(A * B) for the group where it is highest; its p-value
#' comes from permuting the group labels.
#'
#' @param x     features x samples abundance matrix (normalized for depth)
#' @param group group per sample (at least two levels)
#' @return data.frame sorted by p-value, then by statistic
indval <- function(x, group, permutations = 9999L, seed = 123L, p_adjust = "BH") {
  x <- as.matrix(x)
  x <- x[rowSums(x) > 0, , drop = FALSE]
  if (!nrow(x)) stop("No taxa with reads in the selected samples.")
  group <- droplevels(factor(group))
  if (length(group) != ncol(x)) stop("`group` must have one value per sample.")
  if (nlevels(group) < 2) stop("At least two groups are needed.")
  n <- as.vector(table(group))
  pa <- (x > 0) * 1
  parts <- function(g) {
    ind <- stats::model.matrix(~ g - 1)
    means <- sweep(x %*% ind, 2, n, "/")
    A <- means / rowSums(means)
    B <- sweep(pa %*% ind, 2, n, "/")
    list(A = A, B = B, stat = sqrt(A * B))
  }
  row_max <- function(m) do.call(pmax, lapply(seq_len(ncol(m)), function(j) m[, j]))
  obs <- parts(group)
  best <- max.col(obs$stat, ties.method = "first")
  stat <- row_max(obs$stat)

  old_seed <- if (exists(".Random.seed", envir = globalenv())) get(".Random.seed", envir = globalenv()) else NULL
  on.exit(if (!is.null(old_seed)) assign(".Random.seed", old_seed, envir = globalenv()), add = TRUE)
  set.seed(seed)
  # Permute in batches: one matrix product per group scores many permutations at once
  hits <- numeric(nrow(x))
  lev <- levels(group)
  done <- 0L
  while (done < permutations) {
    k <- min(500L, permutations - done)
    perm <- vapply(seq_len(k), function(i) sample(as.integer(group)), integer(length(group)))
    score <- lapply(seq_along(lev), function(j) {
      ind <- (perm == j) * 1
      list(mean = x %*% ind / n[j], fid = pa %*% ind / n[j])
    })
    total <- Reduce(`+`, lapply(score, `[[`, "mean"))
    best_sq <- do.call(pmax, lapply(score, function(z) z$mean / total * z$fid))
    hits <- hits + rowSums(sqrt(best_sq) >= stat - 1e-9)
    done <- done + k
  }
  p <- (hits + 1) / (permutations + 1)
  pick <- cbind(seq_len(nrow(x)), best)
  out <- data.frame(ID = rownames(x), Group = levels(group)[best], IndVal = stat,
                    Specificity = obs$A[pick], Fidelity = obs$B[pick],
                    p.value = p, p.adjusted = stats::p.adjust(p, p_adjust),
                    stringsAsFactors = FALSE)
  out <- out[order(out$p.value, -out$IndVal), ]
  rownames(out) <- NULL
  out
}

#' Can one perfect indicator stay significant after correction?
#'
#' The smallest possible p-value is limited by the number of permutations and by
#' how many distinct ways the samples can be split into the two groups.
#' @return TRUE when a single taxon could reach adjusted p <= alpha
indval_has_power <- function(n1, n2, taxa, permutations = 9999L, alpha = 0.05) {
  splits <- choose(n1 + n2, n1) / (if (n1 == n2) 2 else 1)
  max(1 / (permutations + 1), 1 / splits) * taxa <= alpha
}

#' XGBoost settings shared by the SHAP model and its cross-validation.
classifier_params <- function(y) {
  list(booster = "gbtree", objective = "binary:logistic", eval_metric = "logloss",
       eta = 0.1, max_depth = 6, subsample = 0.8, colsample_bytree = 0.8, nthread = 1,
       scale_pos_weight = sum(y == 0) / sum(y == 1))
}

#' Mean of sensitivity and specificity; 0.5 is guessing.
balanced_accuracy <- function(truth, pred) {
  mean(c(mean(pred[truth == 1] == 1), mean(pred[truth == 0] == 0)))
}

#' Repeated, stratified cross-validation of the exploratory classifier.
#' @param X samples x features matrix; @param y 0/1 labels
#' @return list(accuracy, folds, repeats)
cv_classifier <- function(X, y, folds = 5L, repeats = 5L, nrounds = 100, seed = 123L) {
  folds <- min(folds, table(y))
  if (folds < 2) stop("Cross-validation needs at least two samples per group.")
  set.seed(seed)
  acc <- replicate(repeats, {
    fold <- integer(length(y))
    for (cl in unique(y)) fold[y == cl] <- sample(rep_len(seq_len(folds), sum(y == cl)))
    pred <- numeric(length(y))
    for (k in seq_len(folds)) {
      tr <- fold != k
      m <- xgboost::xgb.train(params = classifier_params(y[tr]), nrounds = nrounds, verbose = 0,
                              data = xgboost::xgb.DMatrix(X[tr, , drop = FALSE], label = y[tr]))
      pred[!tr] <- stats::predict(m, xgboost::xgb.DMatrix(X[!tr, , drop = FALSE])) > 0.5
    }
    balanced_accuracy(y, pred)
  })
  list(accuracy = mean(acc), folds = as.integer(folds), repeats = as.integer(repeats))
}
