# each row is (a, b, c, d, e, f, p) for  x' = a*x + b*y + e ;  y' = c*x + d*y + f
ifs <- function(...) matrix(c(...), ncol = 7, byrow = TRUE)

fern_sets <- list(
  barnsley = list(
    label = "Barnsley (black spleenwort)",
    col   = "#2fbf4f",
    m = ifs(
      0.00,  0.00,  0.00, 0.16,  0.000, 0.00, 0.01,
      0.85,  0.04, -0.04, 0.85,  0.000, 1.60, 0.85,
      0.20, -0.26,  0.23, 0.22,  0.000, 1.60, 0.07,
      -0.15,  0.28,  0.26, 0.24,  0.000, 0.44, 0.07)),
  
  thelypteridaceae = list(
    label = "Thelypteridaceae",
    col   = "#7fd14a",
    m = ifs(
      0.000,  0.000,  0.000, 0.25, -0.000, -0.400, 0.02,
      0.950,  0.005, -0.005, 0.93, -0.002,  0.500, 0.84,
      0.035, -0.200,  0.160, 0.04, -0.090,  0.020, 0.07,
      -0.040,  0.200,  0.160, 0.04,  0.083,  0.120, 0.07)),
  
  leptosporangiate = list(
    label = "Leptosporangiate (Cyclosorus)",
    col   = "#35a89b",
    m = ifs(
      0.00,  0.00,  0.00, 0.25, 0, -0.14, 0.02,
      0.85,  0.02, -0.02, 0.83, 0,  1.00, 0.84,
      0.09, -0.28,  0.30, 0.11, 0,  0.60, 0.07,
      -0.09,  0.28,  0.30, 0.09, 0,  0.70, 0.07)),
  
  fishbone = list(
    label = "Fishbone",
    col   = "#9bbf5a",
    m = ifs(
      0.000,  0.000,  0.000, 0.25, -0.000, -0.400, 0.02,
      0.950,  0.002, -0.002, 0.93, -0.002,  0.500, 0.84,
      0.035, -0.110,  0.270, 0.01, -0.050,  0.005, 0.07,
      -0.040,  0.110,  0.270, 0.01,  0.047,  0.060, 0.07))
)

# ---- chaos game ------------------------------------------------------------
chaos_game <- function(m, n = 2e5, burn = 200) {
  N   <- n + burn
  k   <- sample.int(nrow(m), N, replace = TRUE, prob = m[, 7])
  pts <- matrix(NA_real_, N, 2)
  x <- 0; y <- 0
  for (i in seq_len(N)) {
    p  <- m[k[i], ]
    xn <- p[1] * x + p[2] * y + p[5]
    y  <- p[3] * x + p[4] * y + p[6]
    x  <- xn
    pts[i, ] <- c(x, y)
  }
  pts[-seq_len(burn), , drop = FALSE]
}


set.seed(41)
op <- par(mfrow = c(1, 4), bg = "black", mar = c(0, 0, 2, 0))
for (f in fern_sets) {
  p <- chaos_game(f$m, n = 3e5)
  plot(p, pch = ".", col = f$col, asp = 1,
       axes = FALSE, ann = FALSE)
  title(f$label, col.main = "grey85", cex.main = 0.9, font.main = 1)
}
par(op)
