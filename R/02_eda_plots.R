# ==============================================================================
# 107.258 Computational Statistics (WS 2026/27, TU Wien)
# Module: R/02_eda_plots.R
# Lead:   Samuel Oberascher (Data Wrangling, EDA & Reproducibility)
# ==============================================================================
# Purpose:
#   - Modular 28x28 upright grayscale image plotter using Base R image()
#   - Class-wise mean & pixel-wise variance maps (highlight zero-variance border)
#   - Multivariate visualization (PC1 vs. PC2 score scatterplot with ellipses)
#   - Uncertainty visualization (cumulative variance explained with CV/bootstrap band)
# ==============================================================================

#' Plot a single 784-length Fashion-MNIST pixel vector upright (28x28)
#'
#' This function takes a numeric vector of length 784 (representing a flattened 28x28 grayscale image)
#'
#' @param pixel_vec Numeric vector of length 784 (row-major order).
#' @param title Optional plot title.
#' @param col Color palette (defaults to white background with dark shoe foreground).
#' @param zlim Optional intensity limits of length 2.
plot_fashion_image <- function(pixel_vec, title = "",
                               col = gray(seq(1, 0, length.out = 256L)),
                               zlim = NULL) {
  stopifnot(is.numeric(pixel_vec), length(pixel_vec) == 784L)
  img_mat <- matrix(pixel_vec, nrow = 28L, ncol = 28L, byrow = TRUE)
  # Base R image() plots row 1 at bottom; reverse rows and transpose for upright view
  img_upright <- t(apply(img_mat, 2L, rev))
  if (is.null(zlim)) zlim <- range(img_upright)
  image(
    x = 1:28,
    y = 1:28,
    z = img_upright,
    col = col,
    zlim = zlim,
    axes = FALSE,
    asp = 1,
    xlab = "",
    ylab = "",
    main = title
  )
  box()
}

# Aufbereitete Trainingsdaten laden
prep <- readRDS("output/models/train_prepared.rds")
X <- prep$X
y <- prep$y
label <- prep$label

dir.create("output/figures", recursive = TRUE, showWarnings = FALSE)

# 1. Zufällige Beispielbilder beider Klassen (Orientierungs-Check)
set.seed(123)
idx_sneaker <- sample(which(y == 0), 4)
idx_boot <- sample(which(y == 1), 4)

png("output/figures/eda_sample_images.png", width = 1400, height = 750, res = 150)
par(mfrow = c(2, 4), mar = c(1, 1, 2.5, 1))
for (i in idx_sneaker) plot_fashion_image(X[i, ], title = paste("Sneaker #", i), zlim = c(0, 1))
for (i in idx_boot) plot_fashion_image(X[i, ], title = paste("Ankle boot #", i), zlim = c(0, 1))
dev.off()

# 2. Klassenweise Mean- und Variance-Maps
mean_sneaker <- colMeans(X[y == 0, ])
mean_boot <- colMeans(X[y == 1, ])
var_sneaker <- apply(X[y == 0, ], 2, var)
var_boot <- apply(X[y == 1, ], 2, var)

heat_col <- hcl.colors(256, "YlOrRd", rev = TRUE)

png("output/figures/eda_mean_var_maps.png", width = 1200, height = 1150, res = 150)
par(mfrow = c(2, 2), mar = c(1.5, 1.5, 3, 1.5))
plot_fashion_image(mean_sneaker, title = "Mean Map: Sneaker", zlim = c(0, max(mean_sneaker, mean_boot)))
plot_fashion_image(mean_boot, title = "Mean Map: Ankle boot", zlim = c(0, max(mean_sneaker, mean_boot)))
plot_fashion_image(var_sneaker, title = "Variance Map: Sneaker", col = heat_col, zlim = c(0, max(var_sneaker, var_boot)))
plot_fashion_image(var_boot, title = "Variance Map: Ankle boot", col = heat_col, zlim = c(0, max(var_sneaker, var_boot)))
dev.off()

# 3. Histogramme und Boxplots (Bildhelligkeit und Anteil aktiver Pixel)
img_mean <- rowMeans(X)
img_active <- rowMeans(X > 0)

col_s <- adjustcolor("steelblue", alpha.f = 0.5)
col_b <- adjustcolor("tomato", alpha.f = 0.5)

png("output/figures/eda_intensity_dist.png", width = 1400, height = 1050, res = 150)
par(mfrow = c(2, 2), mar = c(4, 4, 3, 1))

hist(img_mean[y == 0], breaks = 30, freq = FALSE, col = col_s,
     xlim = range(img_mean), main = "Mittlere Pixelintensität", xlab = "Intensität [0, 1]")
hist(img_mean[y == 1], breaks = 30, freq = FALSE, col = col_b, add = TRUE)
legend("topright", c("Sneaker", "Ankle boot"), fill = c(col_s, col_b), bty = "n")

boxplot(img_mean ~ label, col = c("steelblue", "tomato"),
        main = "Boxplot: Mittlere Intensität", xlab = "", ylab = "Intensität")

hist(img_active[y == 0], breaks = 30, freq = FALSE, col = col_s,
     xlim = range(img_active), main = "Anteil aktiver Pixel (> 0)", xlab = "Anteil")
hist(img_active[y == 1], breaks = 30, freq = FALSE, col = col_b, add = TRUE)

boxplot(img_active ~ label, col = c("steelblue", "tomato"),
        main = "Boxplot: Aktive Pixel", xlab = "", ylab = "Anteil")
dev.off()

# 4. Varianz-Unsicherheitskurve (sortierte Pixelvarianz + 95%-Konfidenzband)
v_s <- sort(var_sneaker, decreasing = TRUE)
v_b <- sort(var_boot, decreasing = TRUE)
n <- sum(y == 0) # 6000 Bilder pro Klasse

ci_s_low <- (n - 1) * v_s / qchisq(0.975, df = n - 1)
ci_s_high <- (n - 1) * v_s / qchisq(0.025, df = n - 1)
ci_b_low <- (n - 1) * v_b / qchisq(0.975, df = n - 1)
ci_b_high <- (n - 1) * v_b / qchisq(0.025, df = n - 1)

ranks <- 1:784

png("output/figures/eda_variance_uncertainty.png", width = 1300, height = 800, res = 150)
plot(ranks, v_b, type = "l", col = "tomato", lwd = 2, ylim = c(0, max(ci_b_high)),
     main = "Sortierte Pixelvarianz mit 95%-Konfidenzband",
     xlab = "Pixel-Rang (absteigend sortiert)", ylab = "Stichprobenvarianz s²")
lines(ranks, v_s, col = "steelblue", lwd = 2)

polygon(c(ranks, rev(ranks)), c(ci_b_low, rev(ci_b_high)), col = col_b, border = NA)
polygon(c(ranks, rev(ranks)), c(ci_s_low, rev(ci_s_high)), col = col_s, border = NA)

legend("topright", c("Ankle boot", "Sneaker"), col = c("tomato", "steelblue"), lwd = 2, bty = "n")
dev.off()

message("[02_eda_plots] EDA figures saved to output/figures/.")