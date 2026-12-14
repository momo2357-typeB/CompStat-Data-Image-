# ==============================================================================
# 107.258 Computational Statistics (WS 2026/27, TU Wien)
# Module: R/02_eda_plots.R
# Lead:   Samuel Oberascher (Data Wrangling, EDA & Reproducibility)
# ==============================================================================
# Purpose:
#   - Modular 28x28 upright grayscale image plotter using Base R image()
#   - Class-wise mean & pixel-wise variance maps (highlight zero-variance border)
#   - Intensity & active-pixel distributions (histograms and boxplots)
#   - Pixel variance uncertainty visualization (95% confidence band)
# ==============================================================================

#' Plot a single 784-length Fashion-MNIST pixel vector upright (28x28)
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
    xaxs = "i",
    yaxs = "i",
    xlab = "",
    ylab = "",
    main = title
  )
  box(col = "gray40")
}

# Load prepared training data
prep <- readRDS("output/models/train_prepared.rds")
X <- prep$X
y <- prep$y
label <- prep$label

dir.create("output/figures", recursive = TRUE, showWarnings = FALSE)

# Colorblind-friendly Okabe-Ito colors (consistent across all project plots)
col_sneaker_solid <- "#0072B2"
col_boot_solid    <- "#D55E00"
col_sneaker_alpha <- adjustcolor(col_sneaker_solid, alpha.f = 0.45)
col_boot_alpha    <- adjustcolor(col_boot_solid, alpha.f = 0.45)

# 1. Random sample images of both classes (orientation check)
set.seed(123)
idx_sneaker <- sample(which(y == 0), 4L)
idx_boot    <- sample(which(y == 1), 4L)

png("output/figures/eda_sample_images.png", width = 1400, height = 780, res = 150)
op <- par(mfrow = c(2, 4), pty = "s", mar = c(0.8, 0.8, 2.2, 0.8), oma = c(0.5, 0.5, 2.2, 0.5))
for (i in idx_sneaker) plot_fashion_image(X[i, ], title = sprintf("Sneaker #%d", i), zlim = c(0, 1))
for (i in idx_boot)    plot_fashion_image(X[i, ], title = sprintf("Ankle boot #%d", i), zlim = c(0, 1))
mtext("Sample Fashion-MNIST Training Images (28x28 Grayscale)", outer = TRUE, side = 3, line = 0.4, cex = 1.2, font = 2)
par(op)
dev.off()

# 2. Class-wise Mean and Variance Maps (square panels, shared scales per row)
mean_sneaker <- colMeans(X[y == 0, ])
mean_boot    <- colMeans(X[y == 1, ])
var_sneaker  <- apply(X[y == 0, ], 2L, var)
var_boot     <- apply(X[y == 1, ], 2L, var)

heat_col <- hcl.colors(256L, "YlOrRd", rev = TRUE)

png("output/figures/eda_mean_var_maps.png", width = 1150, height = 1200, res = 150)
op <- par(mfrow = c(2, 2), pty = "s", mar = c(1.2, 1.2, 2.6, 1.2), oma = c(0.5, 0.5, 2.2, 0.5))
plot_fashion_image(mean_sneaker, title = "Mean Map: Sneaker",
                   zlim = c(0, max(mean_sneaker, mean_boot)))
plot_fashion_image(mean_boot, title = "Mean Map: Ankle boot",
                   zlim = c(0, max(mean_sneaker, mean_boot)))
plot_fashion_image(var_sneaker, title = "Variance Map: Sneaker", col = heat_col,
                   zlim = c(0, max(var_sneaker, var_boot)))
plot_fashion_image(var_boot, title = "Variance Map: Ankle boot", col = heat_col,
                   zlim = c(0, max(var_sneaker, var_boot)))
mtext("Class-Wise Mean Intensities and Pixel Variances (Shared Scales per Row)",
      outer = TRUE, side = 3, line = 0.4, cex = 1.1, font = 2)
par(op)
dev.off()

# 3. Histograms and Boxplots (mean image intensity & active pixel fraction)
img_mean   <- rowMeans(X)
img_active <- rowMeans(X > 0)

breaks_mean   <- seq(min(img_mean), max(img_mean), length.out = 31L)
breaks_active <- seq(min(img_active), max(img_active), length.out = 31L)

h_mean_s   <- hist(img_mean[y == 0], breaks = breaks_mean, plot = FALSE)
h_mean_b   <- hist(img_mean[y == 1], breaks = breaks_mean, plot = FALSE)
h_active_s <- hist(img_active[y == 0], breaks = breaks_active, plot = FALSE)
h_active_b <- hist(img_active[y == 1], breaks = breaks_active, plot = FALSE)

png("output/figures/eda_intensity_dist.png", width = 1400, height = 1050, res = 150)
op <- par(mfrow = c(2, 2), mar = c(4.2, 4.5, 3.0, 1.2), las = 1)

# Top-left: Mean pixel intensity histogram
plot(h_mean_s, freq = FALSE, col = col_sneaker_alpha, border = "gray35",
     xlim = range(breaks_mean), ylim = c(0, max(h_mean_s$density, h_mean_b$density) * 1.08),
     main = "Mean Pixel Intensity Distribution", xlab = "Mean intensity [0, 1]", ylab = "Density")
grid(col = "gray90", lty = "dotted")
plot(h_mean_s, freq = FALSE, col = col_sneaker_alpha, border = "gray35", add = TRUE)
plot(h_mean_b, freq = FALSE, col = col_boot_alpha, border = "gray35", add = TRUE)
legend("topright", c("Sneaker", "Ankle boot"),
       fill = c(col_sneaker_alpha, col_boot_alpha), border = "gray35", bty = "n")

# Top-right: Mean pixel intensity boxplot
boxplot(img_mean ~ label, col = c(col_sneaker_solid, col_boot_solid),
        main = "Boxplot: Mean Pixel Intensity", xlab = "", ylab = "Mean intensity [0, 1]",
        outpch = 16, outcex = 0.55, outcol = adjustcolor("black", alpha.f = 0.4))
grid(nx = NA, ny = NULL, col = "gray90", lty = "dotted")

# Bottom-left: Active pixel fraction histogram
plot(h_active_s, freq = FALSE, col = col_sneaker_alpha, border = "gray35",
     xlim = range(breaks_active), ylim = c(0, max(h_active_s$density, h_active_b$density) * 1.08),
     main = "Fraction of Active Pixels (> 0)", xlab = "Active pixel fraction", ylab = "Density")
grid(col = "gray90", lty = "dotted")
plot(h_active_s, freq = FALSE, col = col_sneaker_alpha, border = "gray35", add = TRUE)
plot(h_active_b, freq = FALSE, col = col_boot_alpha, border = "gray35", add = TRUE)
legend("topright", c("Sneaker", "Ankle boot"),
       fill = c(col_sneaker_alpha, col_boot_alpha), border = "gray35", bty = "n")

# Bottom-right: Active pixel fraction boxplot
boxplot(img_active ~ label, col = c(col_sneaker_solid, col_boot_solid),
        main = "Boxplot: Active Pixel Fraction", xlab = "", ylab = "Active pixel fraction",
        outpch = 16, outcex = 0.55, outcol = adjustcolor("black", alpha.f = 0.4))
grid(nx = NA, ny = NULL, col = "gray90", lty = "dotted")

par(op)
dev.off()

# 4. Sorted Pixel Variance with 95% Confidence Band
v_s <- sort(var_sneaker, decreasing = TRUE)
v_b <- sort(var_boot, decreasing = TRUE)
n_class <- sum(y == 0) # 6,000 images per class

ci_s_low  <- (n_class - 1) * v_s / qchisq(0.975, df = n_class - 1)
ci_s_high <- (n_class - 1) * v_s / qchisq(0.025, df = n_class - 1)
ci_b_low  <- (n_class - 1) * v_b / qchisq(0.975, df = n_class - 1)
ci_b_high <- (n_class - 1) * v_b / qchisq(0.025, df = n_class - 1)

ranks <- seq_along(v_s)

png("output/figures/eda_variance_uncertainty.png", width = 1300, height = 780, res = 150)
op <- par(mar = c(4.5, 4.8, 3.2, 1.5), las = 1)
plot(ranks, v_b, type = "n", ylim = c(0, max(ci_b_high) * 1.05),
     main = "Sorted Pixel Variance with 95% Confidence Band",
     xlab = "Pixel Rank (Descending Variance)", ylab = expression("Sample Variance " * s^2))
grid(col = "gray88", lty = "dotted")
polygon(c(ranks, rev(ranks)), c(ci_b_low, rev(ci_b_high)), col = col_boot_alpha, border = NA)
polygon(c(ranks, rev(ranks)), c(ci_s_low, rev(ci_s_high)), col = col_sneaker_alpha, border = NA)
lines(ranks, v_b, col = col_boot_solid, lwd = 2)
lines(ranks, v_s, col = col_sneaker_solid, lwd = 2)
legend("topright", c("Ankle boot (n = 6,000)", "Sneaker (n = 6,000)"),
       col = c(col_boot_solid, col_sneaker_solid), lwd = 2.2, bty = "n")
par(op)
dev.off()

message("[02_eda_plots] EDA figures saved to output/figures/.")
