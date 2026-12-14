# Fashion-MNIST: Sneaker (0) vs. Ankle boot (1)
# Run from the repository root, after R/01_data_prep.R.
# Input: output/models/train_prepared.rds. No hold-out data are read.

classification_curve <- function(y, p) {
  # Combine tied scores before computing threshold-based curves.
  ord <- order(p, decreasing = TRUE)
  ends <- cumsum(rle(p[ord])$lengths)
  tp <- cumsum(y[ord] == 1L)[ends]
  fp <- ends - tp
  data.frame(fpr = c(0, fp / sum(y == 0L)),
             recall = c(0, tp / sum(y == 1L)),
             precision = c(1, tp / ends))
}

trapz <- function(x, y) sum(diff(x) * (head(y, -1) + tail(y, -1)) / 2)

model_metrics <- function(y, p) {
  curve <- classification_curve(y, p)
  predicted <- p >= 0.5
  c(roc_auc = trapz(curve$fpr, curve$recall),
    pr_auc = trapz(curve$recall, curve$precision),
    brier = mean((y - p)^2),
    accuracy = mean(predicted == y))
}

calibration_bins <- function(y, p) {
  bins <- cut(p, breaks = seq(0, 1, by = 0.1), include.lowest = TRUE)
  do.call(rbind, lapply(split(seq_along(p), bins, drop = TRUE), function(i) {
    data.frame(mean_predicted = mean(p[i]), observed = mean(y[i]), n = length(i))
  }))
}

fit_logit <- function(x, y, newx) {
  warnings <- character()
  fit <- withCallingHandlers(
    glm(y ~ ., data = data.frame(y = y, x), family = binomial()),
    warning = function(w) {
      warnings <<- c(warnings, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )
  p <- withCallingHandlers(
    predict(fit, newdata = data.frame(newx), type = "response"),
    warning = function(w) {
      warnings <<- c(warnings, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )
  list(p = as.numeric(p), converged = fit$converged, iterations = fit$iter,
       rank = fit$rank, columns_with_intercept = ncol(x) + 1L,
       warnings = paste(unique(warnings), collapse = "; "))
}

run_models_cv <- function(train_path = "output/models/train_prepared.rds") {
  if (!requireNamespace("glmnet", quietly = TRUE)) {
    stop("Install glmnet first: install.packages('glmnet')")
  }
  d <- readRDS(train_path)
  X <- d$X
  y <- d$y
  fold <- d$fold
  stopifnot(is.matrix(X), is.numeric(X), all(is.finite(X)),
            length(y) == nrow(X), length(fold) == nrow(X),
            setequal(y, 0:1), setequal(fold, 1:5),
            all(table(y, fold) > 0L))

  models <- c("PCA GLM", "PCA Lasso", "Raw-pixel GLM")
  oof <- matrix(NA_real_, nrow(X), length(models), dimnames = list(NULL, models))
  diagnostics <- vector("list", 5L)

  for (f in 1:5) {
    message("[05_models_cv] Outer fold ", f, "/5")
    tr <- fold != f
    va <- !tr

    # Refit centering and PCA inside each outer training split.
    center <- colMeans(X[tr, , drop = FALSE])
    xtr <- sweep(X[tr, , drop = FALSE], 2L, center, "-")
    xva <- sweep(X[va, , drop = FALSE], 2L, center, "-")
    s <- svd(xtr, nu = 0L)
    stopifnot(sum(s$d^2) > 0)
    k <- which(cumsum(s$d^2) / sum(s$d^2) >= 0.80)[1L]
    loadings <- s$v[, seq_len(k), drop = FALSE]
    pc_tr <- xtr %*% loadings
    pc_va <- xva %*% loadings
    colnames(pc_tr) <- colnames(pc_va) <- paste0("PC", seq_len(k))

    # Raw-pixel baseline uses the same feature count, selected only on train.
    pixel_var <- colSums(xtr^2)
    raw <- head(order(pixel_var, decreasing = TRUE, method = "radix"), k)
    raw_tr <- X[tr, raw, drop = FALSE]
    raw_va <- X[va, raw, drop = FALSE]
    colnames(raw_tr) <- colnames(raw_va) <- paste0("pixel", raw)

    pca_glm <- fit_logit(pc_tr, y[tr], pc_va)
    raw_glm <- fit_logit(raw_tr, y[tr], raw_va)

    # Tune lambda by binomial deviance on the four remaining folds.
    # PCA is frozen at the outer-training fit during lambda selection;
    # neither that fit nor lambda selection sees the outer validation fold.
    inner_fold <- match(fold[tr], sort(unique(fold[tr])))
    lasso <- glmnet::cv.glmnet(pc_tr, y[tr], family = "binomial",
                               alpha = 1, foldid = inner_fold,
                               type.measure = "deviance")
    oof[va, "PCA GLM"] <- pca_glm$p
    oof[va, "PCA Lasso"] <- as.numeric(predict(lasso, newx = pc_va,
                                               s = "lambda.min", type = "response"))
    oof[va, "Raw-pixel GLM"] <- raw_glm$p

    diagnostic_row <- function(model, fit) {
      data.frame(fold = f, model = model, k = k, lambda_min = NA_real_,
                 converged = fit$converged, irls_iterations = fit$iterations,
                 rank = fit$rank, columns_with_intercept = fit$columns_with_intercept,
                 warnings = fit$warnings)
    }
    diagnostics[[f]] <- rbind(
      diagnostic_row("PCA GLM", pca_glm),
      data.frame(fold = f, model = "PCA Lasso", k = k, lambda_min = lasso$lambda.min,
                 converged = NA, irls_iterations = NA_integer_, rank = NA_integer_,
                 columns_with_intercept = NA_integer_, warnings = ""),
      diagnostic_row("Raw-pixel GLM", raw_glm)
    )
  }
  stopifnot(all(is.finite(oof)), all(oof >= 0 & oof <= 1))

  by_fold <- do.call(rbind, lapply(1:5, function(f) {
    i <- fold == f
    do.call(rbind, lapply(models, function(m) {
      data.frame(fold = f, model = m, as.list(model_metrics(y[i], oof[i, m])))
    }))
  }))
  summary <- do.call(rbind, lapply(models, function(m) {
    metrics <- by_fold[by_fold$model == m, 3:6]
    data.frame(model = m, as.list(colMeans(metrics)),
               as.list(setNames(vapply(metrics, sd, numeric(1L)),
                                paste0(names(metrics), "_sd"))))
  }))
  confusion <- lapply(setNames(models, models), function(m) {
    table(actual = factor(y, levels = 0:1, labels = c("Sneaker", "Ankle boot")),
          predicted = factor(as.integer(oof[, m] >= 0.5), levels = 0:1,
                             labels = c("Sneaker", "Ankle boot")))
  })

  list(by_fold = by_fold, summary = summary, diagnostics = do.call(rbind, diagnostics),
       confusion = confusion, predictions = data.frame(label = y, fold = fold,
                                                       oof, check.names = FALSE), threshold = 0.5)
}

plot_models_cv <- function(results) {
  models <- results$summary$model
  y <- results$predictions$label
  cols <- c("#0072B2", "#D55E00", "#009E73")
  ltys <- seq_along(models)
  curves <- lapply(models, function(m) classification_curve(y, results$predictions[[m]]))
  bins <- lapply(models, function(m) calibration_bins(y, results$predictions[[m]]))
  for (m in seq_along(models)) stopifnot(sum(bins[[m]]$n) == length(y))
  old <- par(mfrow = c(1, 3), mar = c(4.2, 4.4, 3.0, 1.2), las = 1)
  on.exit(par(old), add = TRUE)

  roc_labels <- sprintf("%s (AUC = %.4f)", models, results$summary$roc_auc)
  pr_labels  <- sprintf("%s (PR = %.4f)", models, results$summary$pr_auc)

  plot(NA, xlim = c(0, 1), ylim = c(0, 1), xlab = "False positive rate",
       ylab = "True positive rate", main = "ROC Curve (5-Fold CV)")
  grid(col = "gray90", lty = "dotted")
  abline(0, 1, col = "grey65", lty = 2)
  for (i in seq_along(models)) {
    lines(curves[[i]]$fpr, curves[[i]]$recall, col = cols[i], lty = ltys[i], lwd = 2.2)
  }
  legend("bottomright", roc_labels, col = cols, lty = ltys, lwd = 2.2, bty = "n", cex = 0.85)

  plot(NA, xlim = c(0, 1), ylim = c(0, 1), xlab = "Recall", ylab = "Precision",
       main = "Precision-Recall Curve")
  grid(col = "gray90", lty = "dotted")
  abline(h = mean(y), col = "grey65", lty = 2)
  for (i in seq_along(models)) {
    lines(curves[[i]]$recall, curves[[i]]$precision, col = cols[i], lty = ltys[i], lwd = 2.2)
  }
  legend("bottomleft", pr_labels, col = cols, lty = ltys, lwd = 2.2, bty = "n", cex = 0.85)

  plot(NA, xlim = c(0, 1), ylim = c(0, 1), xlab = "Mean predicted probability",
       ylab = "Observed ankle-boot fraction", main = "Calibration Curve")
  grid(col = "gray90", lty = "dotted")
  abline(0, 1, col = "grey65", lty = 2)
  for (i in seq_along(models)) {
    lines(bins[[i]]$mean_predicted, bins[[i]]$observed, type = "b", pch = 14 + i,
          col = cols[i], lty = ltys[i], lwd = 2.2)
  }
  legend("topleft", models, col = cols, lty = ltys, pch = 14 + seq_along(models),
         lwd = 2.2, bty = "n", cex = 0.85)
  invisible(results)
}

# ==============================================================================
# Hauck-Donner-Diagnostik (Optimization & Convergence Check)
# ==============================================================================
# Idee: Bei extrem guter Trennung zwischen Sneaker und Ankle boot werden die
# Regressionskoeffizienten (beta) sehr groß, während die Standardfehler noch
# schneller wachsen. Dadurch wirkt der übliche Wald-p-Wert (aus summary(glm))
# fälschlicherweise insignifikant (p > 0.05).
# Lösung: Wir vergleichen den Wald-p-Wert mit dem Likelihood-Ratio-Test (drop1),
# der gegen diesen Effekt immun ist.

check_hauck_donner <- function(train_path = "output/models/train_prepared.rds",
                               var_threshold = 0.80) {
  # 1. Aufbereitete Trainingsdaten laden
  d <- readRDS(train_path)
  X <- d$X
  y <- d$y
  
  # 2. PCA auf den Trainingsdaten berechnen (gleiche Logik wie in der CV)
  center <- colMeans(X)
  xc <- sweep(X, 2L, center, "-")
  s <- svd(xc, nu = 0L)
  k <- which(cumsum(s$d^2) / sum(s$d^2) >= var_threshold)[1L]
  
  pc_scores <- xc %*% s$v[, seq_len(k), drop = FALSE]
  colnames(pc_scores) <- paste0("PC", seq_len(k))
  
  # 3. Logistisches Modell (PCA GLM) einmal auf allen Trainingsdaten fitten
  df_fit <- data.frame(y = y, pc_scores)
  fit <- glm(y ~ ., data = df_fit, family = binomial())
  
  # 4. Zwei Signifikanz-Tests vergleichen:
  #    a) Wald-Test (anfällig für Hauck-Donner)
  wald <- summary(fit)$coefficients[-1L, , drop = FALSE] # ohne Intercept
  
  #    b) Likelihood-Ratio-Test (stabil / immun gegen Hauck-Donner)
  lrt <- drop1(fit, test = "Chisq")[-1L, , drop = FALSE] # ohne Intercept
  
  # 5. Übersichtliche Vergleichstabelle bauen
  ergebnis_tabelle <- data.frame(
    Komponente  = rownames(wald),
    Koeffizient = round(wald[, "Estimate"], 3),
    Std_Fehler  = round(wald[, "Std. Error"], 3),
    Wald_p      = signif(wald[, "Pr(>|z|)"], 3),
    LRT_p       = signif(lrt[, "Pr(>Chi)"], 3),
    row.names   = NULL
  )
  
  # 6. Warn-Spalte: Wann liegt ein Hauck-Donner-Verdacht vor?
  # Wenn |Koeffizient| > 5 oder Std_Fehler > 2 ist UND gleichzeitig
  # der Wald-Test unauffällig wirkt (Wald_p > 0.05), obwohl LRT signifikant ist (LRT_p < 0.01).
  ergebnis_tabelle$Hauck_Donner_Verdacht <-
    (abs(ergebnis_tabelle$Koeffizient) > 5 | ergebnis_tabelle$Std_Fehler > 2) &
    (ergebnis_tabelle$Wald_p > 0.05 & ergebnis_tabelle$LRT_p < 0.01)
  
  # Alle wichtigen Kennzahlen gebündelt zurückgeben
  list(
    konvergiert       = fit$converged,
    irls_iterationen  = fit$iter,
    max_koeffizient   = max(abs(ergebnis_tabelle$Koeffizient)),
    max_std_fehler    = max(ergebnis_tabelle$Std_Fehler),
    anzahl_verdacht   = sum(ergebnis_tabelle$Hauck_Donner_Verdacht),
    tabelle           = ergebnis_tabelle
  )
}

# ==============================================================================
# Hauptausführung (startet automatisch beim Klick auf "Source")
# ==============================================================================
if (isTRUE(getOption("compstat.run_models_cv", TRUE))) {
  # 1. 5-Fold Cross-Validation laufen lassen
  cv_results <- run_models_cv()
  
  # 2. Hauck-Donner-Check ausführen und im Ergebnis-Objekt mitspeichern
  message("[05_models_cv] Starte Hauck-Donner-Check für PCA GLM...")
  hd_results <- check_hauck_donner()
  cv_results$hauck_donner <- hd_results
  
  # 3. Gesamtes Ergebnis abspeichern
  saveRDS(cv_results, "output/models/models_cv.rds")
  
  # 4. Vergleichs-Plots (ROC, PR, Calibration) automatisch als PNG speichern
  dir.create("output/figures", recursive = TRUE, showWarnings = FALSE)
  png("output/figures/fig_05_models_cv.png", width = 1400, height = 500, res = 130)
  plot_models_cv(cv_results)
  dev.off()
  
  # 5. Ergebnisse übersichtlich in der Konsole ausgeben
  print(cv_results$summary, row.names = FALSE, digits = 4)
  message(sprintf(
    "[05_models_cv] Hauck-Donner-Check -> Konvergiert: %s (%d IRLS-Schritte) | Max |beta| = %.2f | Max SE = %.2f | Verdachtsfälle: %d",
    hd_results$konvergiert,
    hd_results$irls_iterationen,
    hd_results$max_koeffizient,
    hd_results$max_std_fehler,
    hd_results$anzahl_verdacht
  ))
}
