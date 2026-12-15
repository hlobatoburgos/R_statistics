# ============================================================
# CHAPTER 1 - DESCRIPTIVE STATISTICS OF ONE VARIABLE
# ============================================================

# 1. CENTRAL TENDENCY

# x: data vector
my_mean <- function(x) sum(x) / length(x)

# x: values, w: weights
my_weighted_mean <- function(x, w) sum(x * w) / sum(w)

# x: values, n: frequencies
my_mean_freq <- function(x, n) sum(x * n) / sum(n)

# x: data vector
my_rms <- function(x) sqrt(sum(x^2) / length(x))

# x: values, n: frequencies
my_rms_freq <- function(x, n) sqrt(sum(n * x^2) / sum(n))


# 2. POSITION

# x: data vector, c: quantile (0.25, 0.5, 0.75...)
my_quantile <- function(x, c) {
  x <- sort(x)
  N <- length(x)
  cN <- c * N
  E <- floor(cN)
  D <- cN - E
  if (D != 0) x[E + 1] else (x[E] + x[E + 1]) / 2
}


# 3. DISPERSION

# x: data vector
my_range <- function(x) max(x) - min(x)

# x: data vector
my_iqr <- function(x) my_quantile(x, 0.75) - my_quantile(x, 0.25)

# x: data vector
my_interpercentile_range <- function(x) {
  my_quantile(x, 0.99) - my_quantile(x, 0.01)
}

# x: data vector, p: reference value
my_mean_deviation <- function(x, p) {
  sum(abs(x - p)) / length(x)
}

# x: values, n: frequencies, p: reference value
my_mean_deviation_freq <- function(x, n, p) {
  sum(n * abs(x - p)) / sum(n)
}

# x: data vector, p: reference value
my_mse <- function(x, p) sum((x - p)^2) / length(x)

# x: values, n: frequencies, p: reference value
my_mse_freq <- function(x, n, p) {
  sum(n * (x - p)^2) / sum(n)
}

# x: data vector; population variance
my_variance <- function(x) {
  mu <- mean(x)
  sum((x - mu)^2) / length(x)
}

# x: values, n: frequencies
my_variance_freq <- function(x, n) {
  N <- sum(n)
  mu <- sum(x * n) / N
  sum(n * (x - mu)^2) / N
}

# sum_x2_n: sum(n*x^2), N: total frequency, mu: mean
my_variance_from_sums <- function(sum_x2_n, N, mu) {
  sum_x2_n / N - mu^2
}

# m2: second ordinary moment, mu: mean
my_variance_from_m2 <- function(m2, mu) m2 - mu^2

# x: data vector
my_sd <- function(x) sqrt(my_variance(x))

# variance: already calculated variance
my_sd_from_variance <- function(variance) sqrt(variance)

# x: data vector; sample variance
my_sample_variance <- function(x) {
  xbar <- mean(x)
  sum((x - xbar)^2) / (length(x) - 1)
}

# x: data vector
my_sample_sd <- function(x) sqrt(my_sample_variance(x))


# 4. COEFFICIENT OF VARIATION

# x: data vector
my_cv <- function(x) my_sd(x) / abs(mean(x))

# mu: mean, sigma: standard deviation
my_cv_from_values <- function(mu, sigma) sigma / abs(mu)

# x: data vector; CV in %
my_cv_percent <- function(x) 100 * my_cv(x)

# mu: mean, sigma: standard deviation
my_cv_percent_from_values <- function(mu, sigma) {
  100 * sigma / abs(mu)
}


# 5. STANDARDISATION

# x: value, mu: mean, sigma: SD
my_z <- function(x, mu, sigma) (x - mu) / sigma

# z: standardised value, mu: mean, sigma: SD
my_x_from_z <- function(z, mu, sigma) mu + z * sigma


# 6. MOMENTS

# x: data, r: order, c: reference point
my_moment <- function(x, r, c) {
  sum((x - c)^r) / length(x)
}

# x: values, n: frequencies, r: order, c: reference point
my_moment_freq <- function(x, n, r, c) {
  sum(n * (x - c)^r) / sum(n)
}

# x: data, r: order
my_ordinary_moment <- function(x, r) {
  sum(x^r) / length(x)
}

# x: values, n: frequencies, r: order
my_ordinary_moment_freq <- function(x, n, r) {
  sum(n * x^r) / sum(n)
}

# x: data, r: order
my_central_moment <- function(x, r) {
  mu <- mean(x)
  sum((x - mu)^r) / length(x)
}

# x: values, n: frequencies, r: order
my_central_moment_freq <- function(x, n, r) {
  N <- sum(n)
  mu <- sum(x * n) / N
  sum(n * (x - mu)^r) / N
}


# 7. ORDINARY / CENTRAL MOMENTS

# m2: second ordinary moment, mu: mean
my_central_moment_2 <- function(m2, mu) m2 - mu^2

# m3: third ordinary moment, m2: second moment, mu: mean
my_central_moment_3 <- function(m3, m2, mu) {
  m3 - 3 * m2 * mu + 2 * mu^3
}

# m4,m3,m2: ordinary moments, mu: mean
my_central_moment_4 <- function(m4, m3, m2, mu) {
  m4 - 4 * m3 * mu + 6 * m2 * mu^2 - 3 * mu^4
}


# 8. MODE

# x: data vector
my_mode <- function(x) {
  f <- table(x)
  m <- as.numeric(names(f)[f == max(f)])
  if (length(m) == length(f)) return(NULL)
  m
}


# 9. OUTLIERS

# IQR / Boxplot Method
# General outliers: k = 1.5 | Extreme outliers: k = 3.0
my_outliers_iqr <- function(x, k = 1.5) {
  q1 <- my_quantile(x, 0.25)
  q3 <- my_quantile(x, 0.75)
  iqr_val <- q3 - q1
  
  lower_bound <- q1 - k * iqr_val
  upper_bound <- q3 + k * iqr_val
  
  x[x < lower_bound | x > upper_bound]
}

# Z-Score Method
# General outliers: threshold = 2 | Extreme outliers: threshold = 3
my_outliers_zscore <- function(x, threshold = 2) {
  mu <- mean(x)
  sigma <- my_sd(x)
  z_scores <- abs(my_z(x, mu, sigma))
  
  x[z_scores > threshold]
}


# 10. SKEWNESS

# mu: mean, mode: mode, sigma: SD
my_pearson_skew <- function(mu, mode, sigma) {
  (mu - mode) / sigma
}

# x: data vector
my_fisher_skew <- function(x) {
  mu3 <- my_central_moment(x, 3)
  sigma <- my_sd(x)
  mu3 / sigma^3
}

# mu3: third central moment, sigma: SD
my_fisher_skew_from_values <- function(mu3, sigma) {
  mu3 / sigma^3
}


# 11. KURTOSIS

# x: data vector
my_kurtosis <- function(x) {
  mu4 <- my_central_moment(x, 4)
  sigma <- my_sd(x)
  mu4 / sigma^4 - 3
}

# mu4: fourth central moment, sigma: SD
my_kurtosis_from_values <- function(mu4, sigma) {
  mu4 / sigma^4 - 3
}


# ============================================================
# CHAPTER 2 - STATISTICAL MODELLING
# ============================================================

# FOR PASSING TABLES TO VALUES X Y WITH LARGE FREQUENCIES USE FOLLOWING:
# For x: values 2, 5, 7, 10 repeated 7, 9, 7, 9 times respectively
# x <- rep(c(2, 5, 7, 10), times = c(7, 9, 7, 9))

# For y: values 0, 1, 2, 3, 4, 5 repeated 7, 12, 6, 3, 3, 2 times respectively
# y <- rep(c(0, 1, 2, 3, 4, 5), times = c(7, 12, 6, 3, 3, 2))


# BIVARIATE GRAPHICS & SCATTER PLOT FUNCTION
# x: independent variable, y: dependent variable, title: plot title
my_scatter_plot <- function(x, y, x_lab = "X", y_lab = "Y", title = "Scatter Diagram") {
  plot(x, y, 
       main = title,
       xlab = x_lab, 
       ylab = y_lab, 
       pch = 19,       # Solid circular points
       col = "blue",   # Point color
       cex = 1.2)      # Point size
  grid()               # Adds a helpful background grid for reading values
}

# 1. BIVARIATE / JOINT DATA

# x,y: paired observations
my_joint_frequency <- function(x, y) table(x, y)

# x,y: paired observations
my_joint_relative_frequency <- function(x, y) {
  table(x, y) / length(x)
}

# F: joint frequency table
my_marginal_x <- function(F) rowSums(F)

# F: joint frequency table
my_marginal_y <- function(F) colSums(F)

# F: joint frequency table
my_total_frequency <- function(F) sum(F)

# Use for bivariate tables maybe
my_median_discrete <- function(x_vals, marg) {
  p <- marg / sum(marg)
  x_vals[which(cumsum(p) >= 0.5)[1]]
}


# 2. CONDITIONAL DISTRIBUTIONS

# 1. Conditional distribution of Y given X (Extracts a ROW)
my_y_given_x <- function(F, x_index) {
  row_data <- F[x_index, ]
  row_data / sum(row_data)
}

# 2. Conditional distribution of X given Y (Extracts a COLUMN)
my_x_given_y <- function(F, y_index) {
  col_data <- F[, y_index]
  col_data / sum(col_data)
}

# y: Y values, F: joint table, x_index: X row
my_mean_y_given_x <- function(y, F, x_index) {
  f <- F[x_index, ]
  sum(y * f) / sum(f)
}

# x: X values, F: joint table, y_index: Y column
my_mean_x_given_y <- function(x, F, y_index) {
  f <- F[y_index, ]
  sum(x * f) / sum(f)
}

# Conditional distribution of Y given a RANGE/SET of X columns
my_y_given_x_range <- function(F, x_indices) {
  cond_freqs <- rowSums(F[, x_indices, drop = FALSE])
  cond_freqs / sum(cond_freqs)
}

# Conditional distribution of X given a RANGE/SET of Y rows
my_x_given_y_range <- function(F, y_indices) {
  cond_freqs <- colSums(F[y_indices, , drop = FALSE])
  cond_freqs / sum(cond_freqs)
}


# 3. INDEPENDENCE

# F: joint frequency table
my_expected_frequencies <- function(F) {
  rx <- rowSums(F)
  cy <- colSums(F)
  N <- sum(F)
  outer(rx, cy) / N
}

# F: joint frequency table
my_independence <- function(F, tolerance = 1e-10) {
  E <- my_expected_frequencies(F)
  all(abs(F - E) < tolerance)
}


# 4. COVARIANCE

# x,y: paired observations
my_covariance <- function(x, y) {
  mx <- mean(x)
  my <- mean(y)
  sum((x - mx) * (y - my)) / length(x)
}

# x,y: class values, F: joint frequency table
my_covariance_freq <- function(x, y, F) {
  N <- sum(F)
  mx <- sum(rowSums(F) * x) / N
  my <- sum(colSums(F) * y) / N
  total <- 0
  
  for (i in seq_along(x)) {
    for (j in seq_along(y)) {
      total <- total + F[i,j] * (x[i] - mx) * (y[j] - my)
    }
  }
  total / N
}

# m11: E(XY), mx: mean X, my: mean Y
my_covariance_from_moments <- function(m11, mx, my) {
  m11 - mx * my
}


# 5. CORRELATION ( r )

# x,y: paired observations
my_correlation <- function(x, y) {
  my_covariance(x, y) / (my_sd(x) * my_sd(y))
}

# cov_xy: covariance, sigma_x/y: standard deviations
my_correlation_from_values <- function(cov_xy, sigma_x, sigma_y) {
  cov_xy / (sigma_x * sigma_y)
}


# 6. SIMPLE LINEAR REGRESSION

# x,y: paired observations; returns intercept and slope of Y/X
my_regression_y_on_x <- function(x, y) {
  b <- my_covariance(x, y) / my_variance(x)
  a <- mean(y) - b * mean(x)
  c(intercept = a, slope = b)
}

# x,y: paired observations; returns intercept and slope of X/Y
my_regression_x_on_y <- function(x, y) {
  b <- my_covariance(x, y) / my_variance(y)
  a <- mean(x) - b * mean(y)
  c(intercept = a, slope = b)
}

# cov_xy: covariance, variance_x: variance of X
my_slope_y_on_x <- function(cov_xy, variance_x) {
  cov_xy / variance_x
}

# cov_xy: covariance, variance_y: variance of Y
my_slope_x_on_y <- function(cov_xy, variance_y) {
  cov_xy / variance_y
}

# mean_x/y: means, slope: regression slope
my_intercept_y_on_x <- function(mean_x, mean_y, slope) {
  mean_y - slope * mean_x
}

# mean_x/y: means, slope: regression slope
my_intercept_x_on_y <- function(mean_x, mean_y, slope) {
  mean_x - slope * mean_y
}

# b_yx: slope of Y on X, var_x: variance of X
my_covariance_from_slope <- function(b_yx, var_x) {
  b_yx * var_x
}

# cov_xy: covariance, b_xy: slope of X on Y
my_variance_y_from_slope <- function(cov_xy, b_xy) {
  cov_xy / b_xy
}

# Draws both regression lines on an existing scatter plot
my_draw_regression_lines <- function(reg_y_x, reg_x_y, col1 = "blue", col2 = "red") {
  abline(a = reg_y_x["intercept"], b = reg_y_x["slope"], col = col1, lwd = 2)
  
  a_inv <- reg_x_y["intercept"]
  b_inv <- reg_x_y["slope"]
  abline(a = -a_inv / b_inv, b = 1 / b_inv, col = col2, lwd = 2)
}

# Calculates the intersection point (x, y) of the two regression lines
my_regression_intersection <- function(reg_y_x, reg_x_y) {
  a1 <- reg_y_x["intercept"]
  b1 <- reg_y_x["slope"]
  a2 <- reg_x_y["intercept"]
  b2 <- reg_x_y["slope"]
  
  A <- matrix(c(-b1, 1, 
                 1, -b2), nrow = 2, byrow = TRUE)
  B <- c(a1, a2)
  
  point <- solve(A, B)
  names(point) <- c("x", "y")
  point
}

# Removes an observation (x0, y0) from summary sums and recalculates regression lines
my_remove_point_regression <- function(N, mean_x, mean_y, var_x, var_y, cov_xy, x0, y0) {
  # 1. Reconstruct original sums
  sum_x  <- N * mean_x
  sum_y  <- N * mean_y
  sum_x2 <- N * (var_x + mean_x^2)
  sum_y2 <- N * (var_y + mean_y^2)
  sum_xy <- N * (cov_xy + mean_x * mean_y)
  
  # 2. Subtract the outlier point
  N_new      <- N - 1
  sum_x_new  <- sum_x - x0
  sum_y_new  <- sum_y - y0
  sum_x2_new <- sum_x2 - x0^2
  sum_y2_new <- sum_y2 - y0^2
  sum_xy_new <- sum_xy - x0*y0
  
  # 3. Calculate new means
  mx_new <- sum_x_new / N_new
  my_new <- sum_y_new / N_new
  
  # 4. Calculate new variances & covariance
  var_x_new  <- (sum_x2_new / N_new) - mx_new^2
  var_y_new  <- (sum_y2_new / N_new) - my_new^2
  cov_xy_new <- (sum_xy_new / N_new) - (mx_new * my_new)
  
  # 5. Calculate new regression slopes and intercepts
  b_yx_new <- my_slope_y_on_x(cov_xy_new, var_x_new)
  a_yx_new <- my_intercept_y_on_x(mx_new, my_new, b_yx_new)
  
  b_xy_new <- my_slope_x_on_y(cov_xy_new, var_y_new)
  a_xy_new <- my_intercept_x_on_y(mx_new, my_new, b_xy_new)
  
  list(
    Y_on_X = c(intercept = a_yx_new, slope = b_yx_new),
    X_on_Y = c(intercept = a_xy_new, slope = b_xy_new)
  )
}

# 7. REGRESSION PREDICTIONS

# x: X value, a: intercept, b: Y/X slope
my_predict_y <- function(x, a, b) a + b * x

# y: Y value, a: intercept, b: X/Y slope
my_predict_x <- function(y, a, b) a + b * y


# 8. REGRESSION USING r

# r: correlation, sigma_x/y: SDs
my_slope_y_on_x_from_r <- function(r, sigma_x, sigma_y) {
  r * sigma_y / sigma_x
}

# r: correlation, sigma_x/y: SDs
my_slope_x_on_y_from_r <- function(r, sigma_x, sigma_y) {
  r * sigma_x / sigma_y
}


# 9. REGRESSION RELATIONSHIPS

# b: Y/X slope, b_prime: X/Y slope
my_r_from_regression_slopes <- function(b, b_prime) {
  r2 <- b * b_prime
  if (r2 < 0) return(NA)
  sign(b) * sqrt(r2)
}

# b,b_prime: two regression slopes (Y on X then X on Y)
my_valid_regression_slopes <- function(b, b_prime) {
  b * b_prime >= 0 && b * b_prime <= 1
}
# cov_xy: covariance, b_yx: slope of Y on X
my_variance_x_from_slope <- function(cov_xy, b_yx) {
  cov_xy / b_yx
}

# var_x: Var(X), b_yx: slope Y/X, b_xy: slope X/Y
my_variance_y_from_variances <- function(var_x, b_yx, b_xy) {
  var_x * (b_yx / b_xy)
}

# var_y: Var(Y), b_yx: slope Y/X, b_xy: slope X/Y
my_variance_x_from_variances <- function(var_y, b_yx, b_xy) {
  var_y * (b_xy / b_yx)
}

# 10. CENTRE OF GRAVITY

# mean_x, mean_y: means of X and Y
my_centre_of_gravity <- function(mean_x, mean_y) {
  c(x = mean_x, y = mean_y)
}


# 11. REGRESSION MSE

# variance_y: Var(Y), slope: Y/X slope, variance_x: Var(X)
my_regression_mse <- function(variance_y, slope, variance_x) {
  variance_y - slope^2 * variance_x
}

# variance_y: Var(Y), r: correlation
my_regression_mse_from_r <- function(variance_y, r) {
  variance_y * (1 - r^2)
}

# variance_y: Var(Y), slope: Y/X slope, variance_x: Var(X)
my_rmse_regression <- function(variance_y, slope, variance_x) {
  sqrt(my_regression_mse(variance_y, slope, variance_x))
}


# 12. COEFFICIENT OF DETERMINATION

# r: correlation
my_r_squared <- function(r) r^2


# 13. VARIANCE DECOMPOSITION

# variance_y: Var(Y), mse: regression MSE
my_explained_variance <- function(variance_y, mse) {
  variance_y - mse
}

# slope: Y/X slope, variance_x: Var(X)
my_variance_y_est <- function(slope, variance_x) {
  slope^2 * variance_x
}


# 14. SPEARMAN

# x,y: paired observations
my_spearman <- function(x, y) {
  cor(rank(x), rank(y))
}


# 15. LOGARITHMIC REGRESSION

# x,y: observations; model y = a + b*ln(x)
my_log_regression <- function(x, y) {
  df <- data.frame(x = x, y = y)
  lm(y ~ log(x), data = df)
}

# x: new X value, model: logarithmic regression model
my_predict_log <- function(x, model) {
  predict(model, newdata = data.frame(x = x))
}


# 16. EXPONENTIAL & PARABOLIC REGRESSION

# EXPONENTIAL REGRESSION: y = a * e^(b * x) ==> ln(y) = ln(a) + b * x
my_exp_regression <- function(x, y) {
  df <- data.frame(x = x, y = y)
  lm(log(y) ~ x, data = df)
}

# Prediction for Exponential Model: e^(ln(y))
my_predict_exp <- function(x_val, model) {
  pred_log <- predict(model, newdata = data.frame(x = x_val))
  unname(exp(pred_log))
}

# PARABOLIC / QUADRATIC REGRESSION: y = a + b*x + c*x^2
my_parabolic_regression <- function(x, y) {
  df <- data.frame(x = x, y = y)
  lm(y ~ x + I(x^2), data = df)
}

# Prediction for Parabolic Model
my_predict_parabolic <- function(x_val, model) {
  unname(predict(model, newdata = data.frame(x = x_val)))
}


# 17. CONTINGENCY TABLE / CHI-SQUARE ---X²---

# F: observed frequency table
my_chi_square <- function(F) {
  E <- my_expected_frequencies(F)
  sum((F - E)^2 / E)
}

# chi_square: chi-square statistic, N: total observations (sum(freq))
my_contingency_coefficient <- function(chi_square, N) {
  sqrt(chi_square / (chi_square + N))
}

# F: observed frequency table
my_contingency_analysis <- function(F) {
  N <- sum(F)
  chi2 <- my_chi_square(F)
  C <- my_contingency_coefficient(chi2, N)
  c(chi_square = chi2, contingency_coefficient = C)
}


# 18. GROUPED BIVARIATE DATA

# lower, upper: class limits
my_class_mark <- function(lower, upper) {
  (lower + upper) / 2
}

# x: X class marks, F: joint frequency table
my_bivariate_mean_x <- function(x, F) {
  N <- sum(F)
  nx <- rowSums(F)
  sum(x * nx) / N
}

# y: Y class marks, F: joint frequency table
my_bivariate_mean_y <- function(y, F) {
  N <- sum(F)
  ny <- colSums(F)
  sum(y * ny) / N
}

# x: X class marks, F: joint frequency table
my_bivariate_variance_x <- function(x, F) {
  N <- sum(F)
  nx <- rowSums(F)
  mx <- sum(x * nx) / N
  sum(nx * (x - mx)^2) / N
}

# y: Y class marks, F: joint frequency table
my_bivariate_variance_y <- function(y, F) {
  N <- sum(F)
  ny <- colSums(F)
  my <- sum(y * ny) / N
  sum(ny * (y - my)^2) / N
}

# x,y: class marks, F: joint frequency table
my_bivariate_covariance <- function(x, y, F) {
  N <- sum(F)
  mx <- my_bivariate_mean_x(x, F)
  my <- my_bivariate_mean_y(y, F)
  total <- 0
  
  for (i in seq_along(x)) {
    for (j in seq_along(y)) {
      total <- total + F[i,j] * (x[i] - mx) * (y[j] - my)
    }
  }
  total / N
}


# 19. REGRESSION FROM GROUPED BIVARIATE DATA

# x,y: class marks, F: joint frequency table
my_bivariate_regression_y_on_x <- function(x, y, F) {
  cov_xy <- my_bivariate_covariance(x, y, F)
  var_x <- my_bivariate_variance_x(x, F)
  b <- cov_xy / var_x
  mx <- my_bivariate_mean_x(x, F)
  my <- my_bivariate_mean_y(y, F)
  a <- my - b * mx
  c(intercept = a, slope = b)
}

# x,y: class marks, F: joint frequency table
my_bivariate_regression_x_on_y <- function(x, y, F) {
  cov_xy <- my_bivariate_covariance(x, y, F)
  var_y <- my_bivariate_variance_y(y, F)
  b <- cov_xy / var_y
  mx <- my_bivariate_mean_x(x, F)
  my <- my_bivariate_mean_y(y, F)
  a <- mx - b * my
  c(intercept = a, slope = b)
}


# 20. MULTIPLE LINEAR REGRESSION

# x,y: predictors, z: dependent variable
my_multiple_regression <- function(x, y, z) {
  lm(z ~ x + y)
}

# x,y: predictors, z: dependent variable
my_multiple_coefficients <- function(x, y, z) {
  coefficients(lm(z ~ x + y))
}

# x,y: predictors, z: dependent variable
my_multiple_predictions <- function(x, y, z) {
  predict(lm(z ~ x + y))
}


# 21. SSE

# actual: observed values, predicted: fitted values
my_sse <- function(actual, predicted) {
  sum((actual - predicted)^2)
}

# model: regression model from lm()
my_sse_model <- function(model) {
  sum(residuals(model)^2)
}


# 22. RESIDUAL VARIANCE

# actual: observed values, predicted: fitted values
my_residual_variance <- function(actual, predicted) {
  sum((actual - predicted)^2) / length(actual)
}


# 23. RESIDUALS

# actual: observed values, predicted: fitted values
my_residuals <- function(actual, predicted) {
  actual - predicted
}


# 24. UNIFIED GOODNESS OF FIT

# Core Adjusted R-squared formula
# actual: observed Y vector, predicted: fitted Y vector, p: number of parameters
my_adjusted_r2 <- function(actual, predicted, p) {
  n <- length(actual)
  sse <- sum((actual - predicted)^2)
  sst <- sum((actual - mean(actual))^2)
  
  # Degrees of freedom correction
  1 - ((sse / (n - p)) / (sst / (n - 1)))
}

# Backward compatibility alias
my_adjusted_r_squared <- function(actual, predicted, num_parameters) {
  my_adjusted_r2(actual, predicted, p = num_parameters)
}

# Root Mean Squared Error (RMSE) in original Y units
my_rmse <- function(actual, predicted) {
  sqrt(sum((actual - predicted)^2) / length(actual))
}

# SPECIFIC MODEL EVALUATORS (ADJUSTED R-SQUARED)

# 1. Simple Linear Regression (p = 2)
my_adj_r2_linear <- function(x, y, reg_y_x) {
  pred <- my_predict_y(x, reg_y_x["intercept"], reg_y_x["slope"])
  my_adjusted_r2(y, pred, p = 2)
}

# 2. Logarithmic Regression (p = 2)
my_adj_r2_log <- function(x, y, model) {
  pred <- my_predict_log(x, model)
  my_adjusted_r2(y, pred, p = 2)
}

# 3. Exponential Regression (p = 2)
# Evaluates fit in the original scale of Y (not log scale)
my_adj_r2_exp <- function(x, y, model) {
  pred <- my_predict_exp(x, model)
  my_adjusted_r2(y, pred, p = 2)
}

# 4. Parabolic Regression (p = 3)
my_adj_r2_parabolic <- function(x, y, model) {
  pred <- my_predict_parabolic(x, model)
  my_adjusted_r2(y, pred, p = 3)
}

# MASTER GOODNESS OF FIT FUNCTION

# Evaluates model performance using Adjusted R2, RMSE, and SSE
# model_type options: "linear_yx", "log", "exp", "parabolic", "multiple"
my_goodness_of_fit <- function(x, y, model, model_type = "linear_yx") {
  
  # Map model type to predictions and parameter counts (p)
  info <- switch(model_type,
    "linear_yx" = list(pred = my_predict_y(x, model["intercept"], model["slope"]), p = 2),
    "log"       = list(pred = my_predict_log(x, model), p = 2),
    "exp"       = list(pred = my_predict_exp(x, model), p = 2),
    "parabolic" = list(pred = my_predict_parabolic(x, model), p = 3),
    "multiple"  = list(pred = predict(model), p = length(coefficients(model))),
    stop("Invalid model_type. Choose: 'linear_yx', 'log', 'exp', 'parabolic', or 'multiple'")
  )
  
  pred <- info$pred
  p    <- info$p
  
  adj_r2 <- my_adjusted_r2(y, pred, p = p)
  rmse   <- my_rmse(y, pred)
  sse    <- sum((y - pred)^2)
  
  c(Adj_R_squared = adj_r2, RMSE = rmse, SSE = sse)
}


# ============================================================
# CHAPTER 3 - TIME SERIES
# ============================================================

# 1. MOVING AVERAGES (TREND-CYCLE) use na.omit() to rid of NA values and [x : y] outside to select terms
my_moving_average <- function(x, k) {
  if (k %% 2 != 0) {
    weights <- rep(1/k, k)
  } else {
    weights <- c(0.5, rep(1, k - 1), 0.5) / k
  }
  as.numeric(stats::filter(x, weights))
}


# 2. MULTIPLICATIVE DECOMPOSITION: SEASONAL INDICES (E) to print use print(res$corrected) or print(res$uncorrected)
my_seasonal_indices <- function(x = NULL, tc = NULL, period = 4, ea_matrix = NULL) {
  # If given an E * A matrix directly
  if (!is.null(ea_matrix)) {
    mat <- ea_matrix
  } else {
    # If given raw x and tc vectors
    est_ale <- x / tc
    mat <- matrix(est_ale, ncol = period, byrow = TRUE)
  }
  
  uncorrected <- colMeans(mat, na.rm = TRUE)
  correction_factor <- period / sum(uncorrected)
  corrected <- uncorrected * correction_factor
  
  list(
    uncorrected = uncorrected,
    corrected = corrected
  )
}

# 3. DESEASONALISATION
my_deseasonalize <- function(x, corrected_indices) {
  full_indices <- rep(corrected_indices, length.out = length(x))
  x / full_indices
}


# 4. RANDOM COMPONENT (A)
my_random_component <- function(x, tc, corrected_indices) {
  full_indices <- rep(corrected_indices, length.out = length(x))
  (x / tc) / full_indices
}


# 5. TRUE TREND REGRESSION deseasonalized->vector of values
my_true_trend_regression <- function(deseasonalized) {
  t <- seq_along(deseasonalized)
  model <- lm(deseasonalized ~ t)
  coefficients(model)
}


# 6. AUTOCORRELATION (CYCLE DETECTION) "Determine if the time series has a cycle of period (lag)"
my_autocorrelation <- function(x, lag) {
  n <- length(x)
  if (n <= lag) return(NA)
  x1 <- head(x, -lag)
  x2 <- tail(x, -lag)
  
  sqrt(summary(lm(x1 ~ x2))$r.squared)
}


# 7. INDEX NUMBERS & DEFLATION

my_simple_index <- function(x_t, x_0) {
  x_t / x_0
}

my_deflation <- function(nominal, cpi_decimal) {
  nominal / cpi_decimal
}
# ==============================================================================
# CHAPTER 4: PROBABILITY THEORY R HELPER
# ==============================================================================

# 1. Laplace Rule & Combinatorics (Sample Spaces & Urn/Selection Problems)
# ------------------------------------------------------------------------------
my_laplace <- function(fav, total) {
  fav / total
}

# Hypergeometric / Urn selection without replacement (e.g., Defective components slide)
# N = total items, K = target/defective items, n = drawn items, k = desired target count
my_urn_prob <- function(N, K, n, k) {
  choose(K, k) * choose(N - K, n - k) / choose(N, n)
}

# Set-based Laplace when sample space E is explicitly defined as a vector/list
my_set_prob <- function(A, E) {
  length(intersect(A, E)) / length(E)
}
# Independent Repeated Trials (At Least One Success & Minimum Rolls/Trials n) p: prob at first time
my_min_trials <- function(p, target_prob = 0.5) {
  n <- ceiling(log(1 - target_prob) / log(1 - p))
  if (isTRUE(all.equal(1 - (1 - p)^n, target_prob))) {
    n <- n + 1
  }
  return(n)
}
# p: probability, n: number of times done, k: amount needed
my_at_least_k <- function(p, n, k = 1) {
  pbinom(k - 1, size = n, prob = p, lower.tail = FALSE)
}

# 2. Axioms of Probability, Unions, Intersections & De Morgan's Laws
# ------------------------------------------------------------------------------
my_prob_rules <- function(pA, pB, pA_inter_B = NULL, pA_union_B = NULL, independent = FALSE) {
  if (independent) {
    pA_inter_B <- pA * pB
  }
  if (!is.null(pA_inter_B) && is.null(pA_union_B)) {
    pA_union_B <- pA + pB - pA_inter_B
  } else if (!is.null(pA_union_B) && is.null(pA_inter_B)) {
    pA_inter_B <- pA + pB - pA_union_B
  }
  
  list(
    P_A           = pA,
    P_B           = pB,
    P_not_A       = 1 - pA,                       # Complement
    P_not_B       = 1 - pB,
    P_A_inter_B   = pA_inter_B,                   # P(A ∩ B)
    P_A_union_B   = pA_union_B,                   # P(A ∪ B) = P(A) + P(B) - P(A ∩ B)
    P_A_only      = pA - pA_inter_B,              # P(A \ B) = P(A ∩ B')
    P_B_only      = pB - pA_inter_B,              # P(B \ A) = P(B ∩ A')
    P_neither     = 1 - pA_union_B,               # De Morgan 1: P(A' ∩ B') = 1 - P(A ∪ B)
    P_not_both    = 1 - pA_inter_B,               # De Morgan 2: P(A' ∪ B') = 1 - P(A ∩ B)
    P_A_given_B   = pA_inter_B / pB,              # P(A | B)
    P_B_given_A   = pA_inter_B / pA,              # P(B | A)
    independent   = isTRUE(all.equal(pA_inter_B, pA * pB)),
    incompatible  = isTRUE(all.equal(pA_inter_B, 0))
  )
}


# 3. Contingency Table Analyzer (2x2 or RxC Tables)
# ------------------------------------------------------------------------------
my_contingency_prob <- function(mat) {
  total <- sum(mat)
  joint <- mat / total
  list(
    joint_prob       = joint,
    row_marginals    = rowSums(joint),
    col_marginals    = colSums(joint),
    cond_row_given_col = sweep(mat, 2, colSums(mat), "/"), # P(Row | Col)
    cond_col_given_row = sweep(mat, 1, rowSums(mat), "/")  # P(Col | Row)
  )
}


# 4. Theorem of Total Probability & Bayes' Theorem (Complete System A1, ..., An)
# ------------------------------------------------------------------------------
# priors: vector P(A_i) summing to 1
# likelihoods: vector P(B | A_i)
my_bayes <- function(priors, likelihoods, names = NULL) {
  if (!isTRUE(all.equal(sum(priors), 1))) {
    warning("Priors do not sum to 1!")
  }
  if (is.null(names)) {
    names <- paste0("A", seq_along(priors))
  }
  
  joint_probs <- priors * likelihoods     # P(A_i ∩ B) = P(A_i) * P(B | A_i)
  p_B <- sum(joint_probs)                 # Total Probability: P(B) = Σ P(A_i)P(B|A_i)
  posteriors <- joint_probs / p_B         # Bayes: P(A_i | B) = P(A_i ∩ B) / P(B)
  
  names(joint_probs) <- names
  names(posteriors)  <- names
  
  list(
    P_B        = p_B,
    P_not_B    = 1 - p_B,
    joint      = joint_probs,
    posteriors = posteriors
  )
}


# 5. Diagnostic Tests Helper (Prevalence, Sensitivity, Specificity -> PPV & NPV)
# ------------------------------------------------------------------------------
# prevalence: P(E), sensitivity: P(+ | E), specificity: P(- | E')
my_diagnostic_test <- function(prevalence, sensitivity, specificity) {
  p_E      <- prevalence
  p_not_E  <- 1 - prevalence
  p_pos_E  <- sensitivity
  p_neg_E  <- 1 - sensitivity
  p_neg_nE <- specificity
  p_pos_nE <- 1 - specificity  # False positive rate P(+ | E')
  
  p_pos <- p_E * p_pos_E + p_not_E * p_pos_nE
  p_neg <- p_E * p_neg_E + p_not_E * p_neg_nE
  
  list(
    P_pos       = p_pos,                        # Total prob of testing +
    P_neg       = p_neg,                        # Total prob of testing -
    PPV         = (p_E * p_pos_E) / p_pos,      # P(E | +)  Positive Predictive Value
    NPV         = (p_not_E * p_neg_nE) / p_neg, # P(E' | -) Negative Predictive Value
    false_pos_E = (p_not_E * p_pos_nE) / p_pos, # P(E' | +)
    false_neg_E = (p_E * p_neg_E) / p_neg       # P(E | -)
  )
}
## ==============================================================================
# CHAPTER 5: RANDOM VARIABLES & PROBABILITY DISTRIBUTIONS (UNIVERSAL)
# ==============================================================================
# ------------------------------------------------------------------------------
# PART A: DISCRETE RANDOM VARIABLES 
# ------------------------------------------------------------------------------

# 1. Discrete Random Variable Summary: PMF, CDF, E(X), Var(X), SD
my_discrete_summary <- function(x, probs) {
  e_x <- sum(x * probs)
  e_x2 <- sum((x^2) * probs)
  var_x <- e_x2 - (e_x^2)
  cdf <- cumsum(probs)
  
  list(
    table = data.frame(x = x, P_X = probs, F_X = cdf),
    expected_value = e_x,
    variance = var_x,
    sd = sqrt(var_x)
  )
}

# 2. Extract PMF (jump sizes) and E(X) from a Discrete Step-Function CDF 
# x_jumps: points where F(x) jumps; cdf_vals: value of F(x) AT each jump point
my_discrete_from_cdf <- function(x_jumps, cdf_vals) {
  probs <- c(cdf_vals[1], diff(cdf_vals))
  my_discrete_summary(x_jumps, probs)
}

# 3. Discrete Interval Probabilities handling open vs. closed endpoints 
# lower_inc / upper_inc: TRUE for '[' or ']', FALSE for '(' or ')'
my_discrete_interval_prob <- function(x_jumps, probs, a, b, 
                                      lower_inc = TRUE, upper_inc = TRUE) {
  cond_low <- if (lower_inc) (x_jumps >= a) else (x_jumps > a)
  cond_high <- if (upper_inc) (x_jumps <= b) else (x_jumps < b)
  sum(probs[cond_low & cond_high])
}


# ------------------------------------------------------------------------------
# PART B: CONTINUOUS RANDOM VARIABLES 
# ------------------------------------------------------------------------------
# TO CREATE CDF FROM PDF USE create_continous_cdf()
# TO CREATE PDF USE function(x){ifelse()}
    
# 1.a Density function plotter
my_plot_pdf <- function(f, lower, upper, main = "Density Function f(x)") {
  curve(Vectorize(f)(x), from = lower - 0.5, to = upper + 0.5, 
        col = "blue", lwd = 2, ylab = "f(x)", xlab = "x", main = main)
  abline(h = 0, v = 0, lty = 2, col = "gray")
}
  #1.b Cumulative distribution plotter: toggle is_cdf FALSE if we pass density ; TRUE if we pass cdf
my_plot_cdf <- function(f, lower, upper, main = "Distribution Function F(x)", is_cdf = FALSE) {
  cdf_fn <- if (is_cdf) f else create_continuous_cdf(f, lower, upper)
  curve(cdf_fn(x), from = lower - 0.5, to = upper + 0.5,
        col = "darkgreen", lwd = 2, ylab = "F(x)", xlab = "x", main = main)
  abline(h = c(0, 1), v = 0, lty = 2, col = "gray")
}
# 2. CDF builder 
create_continuous_cdf <- function(f, lower, upper) {
  function(x) {
    sapply(x, function(val) {
      if (val < lower) return(0)
      if (val > upper) return(1)
      integrate(f, lower = lower, upper = val, subdivisions = 1000)$value
    })
  }
}

# 3. Expected Value E(X)
my_continuous_expected_value <- function(f, lower, upper) {
  g <- function(x) x * f(x)
  integrate(g, lower = lower, upper = upper, subdivisions = 1000)$value
}
# 4.Recover Density f(x) from a continuous CDF expression F(x)
cdf_to_pdf <- function(F_expr, lower, upper) {
  d_expr <- D(F_expr, "x")
  function(x) {
    ifelse(x >= lower & x <= upper, eval(d_expr, envir = list(x = x)), 0)
  }
}
# 5. Variance and Standard Deviation f->density
my_continuous_variance <- function(f, lower, upper) {
  e_x <- my_continuous_expected_value(f, lower, upper)
  g_sq <- function(x) (x^2) * f(x)
  e_x2 <- integrate(g_sq, lower = lower, upper = upper, subdivisions = 1000)$value
  var_x <- e_x2 - (e_x^2)
  sd_x <- sqrt(var_x)
  
  list(variance = var_x, sd = sd_x)
}

# 6. Quantile Finder (Median & Quartiles)   |||||| MEDIAN |||||| -> SET P TO 0.5 
my_continuous_quantile <- function(f, lower, upper, p) {
  cdf <- create_continuous_cdf(f, lower, upper)
  obj <- function(x) cdf(x) - p
  uniroot(obj, interval = c(lower, upper))$root
}

# 7. Interquartile Range
my_continuous_iqr <- function(f, lower, upper) {
  q1 <- my_continuous_quantile(f, lower, upper, 0.25)
  q3 <- my_continuous_quantile(f, lower, upper, 0.75)
  list(Q1 = q1, Q3 = q3, IQR = q3 - q1)
}

# 8. Probability in interval P(a <= X <= b)
my_continuous_prob_interval <- function(f, lower, upper, a, b) {
  cdf <- create_continuous_cdf(f, lower, upper)
  cdf(b) - cdf(a)
}

# 9. Tail probability P(X <= x) or P(X >= x) 
my_continuous_prob_tail <- function(f, lower, upper, val, lower_tail = TRUE) {
  cdf <- create_continuous_cdf(f, lower, upper)
  if (lower_tail) {
    cdf(val)
  } else {
    1 - cdf(val)
  }
}

# 10. Conditional probability P(X <= a | X <= b)
my_continuous_cond_prob <- function(f, lower, upper, a, b) {
  cdf <- create_continuous_cdf(f, lower, upper)
  cdf(min(a, b)) / cdf(b)
}

# 11. Mode Finder on [lower, upper] 
my_continuous_mode <- function(f, lower, upper) {
  optimize(f, interval = c(lower, upper), maximum = TRUE)$maximum
}

# 12. Solve for unknown limit 'c' given P(a <= X <= c) = target_prob 
my_solve_upper_limit <- function(f, lower, upper, a, target_prob) {
  cdf <- create_continuous_cdf(f, lower, upper)
  obj <- function(c_val) (cdf(c_val) - cdf(a)) - target_prob
  uniroot(obj, interval = c(a, upper))$root
}

# 13. Solve for single normalization constant k: f(x) = k * g(x)
my_solve_single_constant <- function(g, lower, upper) {
  1 / integrate(g, lower = lower, upper = upper, subdivisions = 1000)$value
}

# 14. Solve for two constants (k1, k2): f(x) = k1*g1(x) + k2*g2(x) 
# Solves: Integral(f) = 1  AND  P(A) / P(B) = cond_prob
my_solve_pdf_constants <- function(g1, g2, lower, upper, 
                                   event_num_bounds, event_den_bounds, cond_prob) {
  I1_full <- integrate(g1, lower, upper)$value
  I2_full <- integrate(g2, lower, upper)$value
  
  I1_num <- integrate(g1, event_num_bounds[1], event_num_bounds[2])$value
  I2_num <- integrate(g2, event_num_bounds[1], event_num_bounds[2])$value
  
  I1_den <- integrate(g1, event_den_bounds[1], event_den_bounds[2])$value
  I2_den <- integrate(g2, event_den_bounds[1], event_den_bounds[2])$value
  
  A_mat <- matrix(c(
    I1_full, I1_num - cond_prob * I1_den,
    I2_full, I2_num - cond_prob * I2_den
  ), nrow = 2)
  
  sol <- solve(A_mat, c(1, 0))
  c(k1 = sol[1], k2 = sol[2])
}
# ------------------------------------------------------------------------------
# PART C: NAMED DISTRIBUTIONS (Binomial, Poisson, Normal)
# ------------------------------------------------------------------------------

# 15. Binomial Distribution Helper 
# type: "exact" P(X = k), "at_most" P(X <= k), "at_least" P(X >= k)
my_binomial_prob <- function(k, n, p, type = "exact") {
  if (type == "exact") dbinom(k, size = n, prob = p)
  else if (type == "at_most") pbinom(k, size = n, prob = p)
  else if (type == "at_least") pbinom(k - 1, size = n, prob = p, lower.tail = FALSE)
}

# 16. Poisson Distribution Helper
# type: "exact" P(X = k), "at_most" P(X <= k), "at_least" P(X >= k)
my_poisson_prob <- function(k, lambda, type = "exact") {
  if (type == "exact") dpois(k, lambda)
  else if (type == "at_most") ppois(k, lambda)
  else if (type == "at_least") ppois(k - 1, lambda, lower.tail = FALSE)
}

# 17. Normal Distribution Helper: Cutoffs, Intervals & Conditional Prob
my_normal_analysis <- function(mu, sigma) {
  list(
    # Cutoffs removing bottom_p and top_p (Ex. 8a)
    cutoffs = function(bottom_p, top_p) {
      c(lower = qnorm(bottom_p, mean = mu, sd = sigma),
        upper = qnorm(1 - top_p, mean = mu, sd = sigma))
    },
    # Probability P(a <= X <= b)
    prob_between = function(a, b) {
      pnorm(b, mean = mu, sd = sigma) - pnorm(a, mean = mu, sd = sigma)
    },
    # Conditional probability P(X > x | a <= X <= b)
    cond_prob_gt_in_interval = function(x, a, b) {
      num <- pnorm(b, mean = mu, sd = sigma) - pnorm(x, mean = mu, sd = sigma)
      den <- pnorm(b, mean = mu, sd = sigma) - pnorm(a, mean = mu, sd = sigma)
      num / den
    }
  )
}
# ------------------------------------------------------------------------------
# ADDITIONS
# ------------------------------------------------------------------------------

# 18. Discrete Uniform Distribution U(a, b)
my_discrete_uniform <- function(values) {
  k <- length(values)
  probs <- rep(1 / k, k)
  my_discrete_summary(x = values, probs = probs)
}

# 19. Geometric Distribution (Trial k >= 1 of first success)
# P(X = k) = (1 - p)^(k - 1) * p
my_geometric_prob <- function(k, p, type = "exact") {
  q <- 1 - p
  res <- if (type == "exact") {
    dgeom(k - 1, prob = p)
  } else if (type == "at_most") {
    pgeom(k - 1, prob = p)
  } else if (type == "at_least") {
    pgeom(k - 2, prob = p, lower.tail = FALSE)
  }
  
  list(
    probability = res,
    mean = 1 / p,
    variance = q / (p^2),
    sd = sqrt(q) / p
  )
}

# 20. Binomial with Automatic Poisson / Normal Approximation
my_binomial_approx <- function(k, n, p, type = "exact") {
  q <- 1 - p
  
  if (n > 30 && (n * p) < 5) {
    method <- paste0("Poisson approximation P(lambda = ", n * p, ")")
    prob <- my_poisson_prob(k, lambda = n * p, type = type)
  } else if (n > 30 && (n * q) < 5) {
    method <- paste0("Poisson approximation on failures P(lambda = ", n * q, ")")
    # Convert successes k to failures (n - k)
    if (type == "exact") prob <- my_poisson_prob(n - k, lambda = n * q, type = "exact")
    else if (type == "at_most") prob <- my_poisson_prob(n - k, lambda = n * q, type = "at_least")
    else if (type == "at_least") prob <- my_poisson_prob(n - k, lambda = n * q, type = "at_most")
  } else if (n > 30 && (n * p) >= 5 && (n * q) >= 5) {
    mu <- n * p
    sigma <- sqrt(n * p * q)
    method <- paste0("Normal approximation N(", round(mu, 2), ", ", round(sigma, 2), ")")
    if (type == "exact") prob <- dnorm(k, mean = mu, sd = sigma)
    else if (type == "at_most") prob <- pnorm(k, mean = mu, sd = sigma)
    else if (type == "at_least") prob <- pnorm(k, mean = mu, sd = sigma, lower.tail = FALSE)
  } else {
    method <- "Exact Binomial B(n, p)"
    prob <- my_binomial_prob(k, n, p, type = type)
  }
  
  list(method_used = method, probability = prob)
}

# 21. Hypergeometric / Combinatorial Probability (Lottery Ex)
# N: total pool (e.g., 49), M: winning numbers drawn (e.g., 6), n: numbers picked (6), k: matches
my_hypergeom_prob <- function(k, N, M, n) {
  dhyper(x = k, m = M, n = N - M, k = n)
}
# ==============================================================================
# CHAPTER 6: STATISTICAL INFERENCE & HYPOTHESIS TESTING
# ==============================================================================

# 1. POINT ESTIMATION & SAMPLE STATISTICS (Grouped or Raw Data)

# Point estimators from raw vector or frequency table (values & frequencies)
my_point_estimators <- function(x, freq = NULL) {
  if (!is.null(freq)) {
    n <- sum(freq)
    mean_val <- sum(x * freq) / n
    # Sample variance (denominator n) and sample quasivariance S^2 (denominator n-1)
    var_n <- sum(freq * (x - mean_val)^2) / n
    quasi_var <- (n / (n - 1)) * var_n
  } else {
    n <- length(x)
    mean_val <- mean(x)
    quasi_var <- var(x) # R's var() uses n-1 by default
    var_n <- quasi_var * ((n - 1) / n)
  }
  
  list(
    n = n,
    sample_mean = mean_val,
    sample_variance_n = var_n,
    quasivariance_S2 = quasi_var,
    quasi_sd_S = sqrt(quasi_var)
  )
}

# Sample proportion estimator
my_sample_proportion <- function(successes, n) {
  p_hat <- successes / n
  list(p_hat = p_hat, se = sqrt(p_hat * (1 - p_hat) / n))
}

# 2. SAMPLING DISTRIBUTIONS (Probabilities for Sample Mean & Quasivariance)

# Probability for Sample Mean X_bar (Normal population / Large n)
# Supports finite population correction if N is provided
my_prob_sample_mean <- function(x_bar, mu, sigma_or_s, n, known_var = TRUE, 
                                N = NULL, lower_tail = TRUE) {
  se <- sigma_or_s / sqrt(n)
  
  # Finite population correction factor if sampling without replacement
  if (!is.null(N)) {
    se <- se * sqrt((N - n) / (N - 1))
  }
  
  stat <- (x_bar - mu) / se
  
  if (known_var || n >= 30) {
    pnorm(stat, lower.tail = lower_tail)
  } else {
    pt(stat, df = n - 1, lower.tail = lower_tail)
  }
}

# Probability for Sample Quasivariance S^2: (n - 1)*S^2 / sigma^2 ~ Chi-sq(n-1)
my_prob_sample_variance <- function(s2, sigma2, n, lower_tail = TRUE) {
  chi_stat <- ((n - 1) * s2) / sigma2
  pchisq(chi_stat, df = n - 1, lower.tail = lower_tail)
}

# 3. CONFIDENCE INTERVALS

# 3A. CI for Population Mean (mu)
my_ci_mean <- function(x_bar, s_or_sigma, n, conf_level = 0.95, known_var = FALSE) {
  alpha <- 1 - conf_level
  se <- s_or_sigma / sqrt(n)
  
  if (known_var || n > 30) {
    crit <- qnorm(1 - alpha / 2)
  } else {
    crit <- qt(1 - alpha / 2, df = n - 1)
  }
  
  margin <- crit * se
  c(lower = x_bar - margin, upper = x_bar + margin)
}

# Required sample size n for a target margin of error E (Mean)
my_sample_size_mean <- function(E, sigma, conf_level = 0.95) {
  alpha <- 1 - conf_level
  z <- qnorm(1 - alpha / 2)
  ceiling((z * sigma / E)^2)
}

# 3B. CI for Population Variance (sigma^2)
my_ci_variance <- function(s2, n, conf_level = 0.95) {
  alpha <- 1 - conf_level
  num <- (n - 1) * s2
  lower <- num / qchisq(1 - alpha / 2, df = n - 1)
  upper <- num / qchisq(alpha / 2, df = n - 1)
  c(lower = lower, upper = upper)
}

# 3C. CI for Population Proportion (p)
my_ci_proportion <- function(p_hat, n, conf_level = 0.95) {
  alpha <- 1 - conf_level
  z <- qnorm(1 - alpha / 2)
  margin <- z * sqrt(p_hat * (1 - p_hat) / n)
  c(lower = p_hat - margin, upper = p_hat + margin)
}

# 3D. CI for Difference of Two Means (mu1 - mu2)
my_ci_diff_means <- function(x1_bar, x2_bar, s1, s2, n1, n2, conf_level = 0.95,
                             known_var = FALSE, equal_var = TRUE) {
  alpha <- 1 - conf_level
  diff <- x1_bar - x2_bar
  
  if (known_var || (n1 + n2 > 30)) {
    crit <- qnorm(1 - alpha / 2)
    se <- sqrt((s1^2 / n1) + (s2^2 / n2))
  } else if (equal_var) {
    df <- n1 + n2 - 2
    sp2 <- ((n1 - 1) * s1^2 + (n2 - 1) * s2^2) / df
    crit <- qt(1 - alpha / 2, df = df)
    se <- sqrt(sp2) * sqrt((1 / n1) + (1 / n2))
  } else {
    # Welch's approximation from slides
    v1 <- s1^2 / n1
    v2 <- s2^2 / n2
    df <- ((v1 + v2)^2) / ((v1^2 / (n1 + 1)) + (v2^2 / (n2 + 1))) - 2
    crit <- qt(1 - alpha / 2, df = df)
    se <- sqrt(v1 + v2)
  }
  
  margin <- crit * se
  c(lower = diff - margin, upper = diff + margin)
}

# 3E. CI for Ratio of Two Variances (sigma1^2 / sigma2^2)
my_ci_ratio_variances <- function(s1_sq, s2_sq, n1, n2, conf_level = 0.95) {
  alpha <- 1 - conf_level
  ratio <- s1_sq / s2_sq
  lower <- ratio / qf(1 - alpha / 2, df1 = n1 - 1, df2 = n2 - 1)
  upper <- ratio / qf(alpha / 2, df1 = n1 - 1, df2 = n2 - 1)
  c(lower = lower, upper = upper)
}

# 3F. CI for Difference of Two Proportions (p1 - p2)
my_ci_diff_proportions <- function(p1_hat, p2_hat, n1, n2, conf_level = 0.95) {
  alpha <- 1 - conf_level
  z <- qnorm(1 - alpha / 2)
  diff <- p1_hat - p2_hat
  se <- sqrt((p1_hat * (1 - p1_hat) / n1) + (p2_hat * (1 - p2_hat) / n2))
  margin <- z * se
  c(lower = diff - margin, upper = diff + margin)
}
# 3G. CI for Population Parameter lambda of a Poisson Distribution P(lambda)
my_ci_poisson <- function(lambda_hat, n, conf_level = 0.95) {
  alpha <- 1 - conf_level
  z <- qnorm(1 - alpha / 2)
  margin <- z * sqrt(lambda_hat / n)
  c(lower = lambda_hat - margin, upper = lambda_hat + margin)
}
# 4. PARAMETRIC HYPOTHESIS TESTS

# Helper to format hypothesis decision
.test_decision <- function(stat, crit_low, crit_high, p_val, alpha) {
  reject <- (stat < crit_low) || (stat > crit_high)
  list(
    statistic = stat,
    critical_region = c(lower = crit_low, upper = crit_high),
    p_value = p_val,
    decision = ifelse(reject, "Reject H0", "Accept H0 (Do not reject)")
  )
}

# 4A. Test for Population Mean (mu)
# alternative: "two.sided", "less", "greater"
my_test_mean <- function(x_bar, mu0, s_or_sigma, n, alpha = 0.05,
                         alternative = "two.sided", known_var = FALSE) {
  se <- s_or_sigma / sqrt(n)
  stat <- (x_bar - mu0) / se
  use_z <- known_var || (n > 30)
  
  if (alternative == "two.sided") {
    crit <- if (use_z) qnorm(1 - alpha / 2) else qt(1 - alpha / 2, df = n - 1)
    p_val <- if (use_z) 2 * pnorm(-abs(stat)) else 2 * pt(-abs(stat), df = n - 1)
    .test_decision(stat, -crit, crit, p_val, alpha)
  } else if (alternative == "less") {
    crit <- if (use_z) qnorm(alpha) else qt(alpha, df = n - 1)
    p_val <- if (use_z) pnorm(stat) else pt(stat, df = n - 1)
    .test_decision(stat, crit, Inf, p_val, alpha)
  } else if (alternative == "greater") {
    crit <- if (use_z) qnorm(1 - alpha) else qt(1 - alpha, df = n - 1)
    p_val <- if (use_z) pnorm(stat, lower.tail = FALSE) else pt(stat, df = n - 1, lower.tail = FALSE)
    .test_decision(stat, -Inf, crit, p_val, alpha)
  }
}

# 4B. Test for Population Variance (sigma^2)
my_test_variance <- function(s2, sigma0_sq, n, alpha = 0.05, alternative = "two.sided") {
  stat <- ((n - 1) * s2) / sigma0_sq
  df <- n - 1
  
  if (alternative == "two.sided") {
    crit_low <- qchisq(alpha / 2, df = df)
    crit_high <- qchisq(1 - alpha / 2, df = df)
    p_val <- 2 * min(pchisq(stat, df = df), pchisq(stat, df = df, lower.tail = FALSE))
    .test_decision(stat, crit_low, crit_high, p_val, alpha)
  } else if (alternative == "less") {
    crit_low <- qchisq(alpha, df = df)
    p_val <- pchisq(stat, df = df)
    .test_decision(stat, crit_low, Inf, p_val, alpha)
  } else if (alternative == "greater") {
    crit_high <- qchisq(1 - alpha, df = df)
    p_val <- pchisq(stat, df = df, lower.tail = FALSE)
    .test_decision(stat, -Inf, crit_high, p_val, alpha)
  }
}

# 4C. Test for Population Proportion (p) - Large Sample Z-test
my_test_proportion <- function(p_hat, p0, n, alpha = 0.05, alternative = "two.sided") {
  # Note: Slide p. 51 uses p_hat*(1-p_hat) in denominator
  se <- sqrt((p_hat * (1 - p_hat)) / n)
  stat <- (p_hat - p0) / se
  
  if (alternative == "two.sided") {
    crit <- qnorm(1 - alpha / 2)
    p_val <- 2 * pnorm(-abs(stat))
    .test_decision(stat, -crit, crit, p_val, alpha)
  } else if (alternative == "less") {
    crit <- qnorm(alpha)
    p_val <- pnorm(stat)
    .test_decision(stat, crit, Inf, p_val, alpha)
  } else if (alternative == "greater") {
    crit <- qnorm(1 - alpha)
    p_val <- pnorm(stat, lower.tail = FALSE)
    .test_decision(stat, -Inf, crit, p_val, alpha)
  }
}

# 4D. Test for Equality of Two Means (mu1 - mu2)
my_test_diff_means <- function(x1_bar, x2_bar, s1, s2, n1, n2, alpha = 0.05,
                               alternative = "two.sided", known_var = FALSE, equal_var = TRUE) {
  diff <- x1_bar - x2_bar
  
  if (known_var || (n1 + n2 > 30)) {
    se <- sqrt((s1^2 / n1) + (s2^2 / n2))
    stat <- diff / se
    use_z <- TRUE
    df <- Inf
  } else if (equal_var) {
    df <- n1 + n2 - 2
    sp2 <- ((n1 - 1) * s1^2 + (n2 - 1) * s2^2) / df
    se <- sqrt(sp2) * sqrt((1 / n1) + (1 / n2))
    stat <- diff / se
    use_z <- FALSE
  } else {
    v1 <- s1^2 / n1
    v2 <- s2^2 / n2
    df <- ((v1 + v2)^2) / ((v1^2 / (n1 + 1)) + (v2^2 / (n2 + 1))) - 2
    se <- sqrt(v1 + v2)
    stat <- diff / se
    use_z <- FALSE
  }
  
  if (alternative == "two.sided") {
    crit <- if (use_z) qnorm(1 - alpha / 2) else qt(1 - alpha / 2, df = df)
    p_val <- if (use_z) 2 * pnorm(-abs(stat)) else 2 * pt(-abs(stat), df = df)
    .test_decision(stat, -crit, crit, p_val, alpha)
  } else if (alternative == "less") {
    crit <- if (use_z) qnorm(alpha) else qt(alpha, df = df)
    p_val <- if (use_z) pnorm(stat) else pt(stat, df = df)
    .test_decision(stat, crit, Inf, p_val, alpha)
  } else if (alternative == "greater") {
    crit <- if (use_z) qnorm(1 - alpha) else qt(1 - alpha, df = df)
    p_val <- if (use_z) pnorm(stat, lower.tail = FALSE) else pt(stat, df = df, lower.tail = FALSE)
    .test_decision(stat, -Inf, crit, p_val, alpha)
  }
}

# 4E. Test for Equality of Two Variances (F-test)
my_test_equality_variances <- function(s1_sq, s2_sq, n1, n2, alpha = 0.05,
                                       alternative = "two.sided") {
  stat <- s1_sq / s2_sq
  df1 <- n1 - 1
  df2 <- n2 - 1
  
  if (alternative == "two.sided") {
    crit_low <- qf(alpha / 2, df1 = df1, df2 = df2)
    crit_high <- qf(1 - alpha / 2, df1 = df1, df2 = df2)
    p_val <- 2 * min(pf(stat, df1, df2), pf(stat, df1, df2, lower.tail = FALSE))
    .test_decision(stat, crit_low, crit_high, p_val, alpha)
  } else if (alternative == "less") {
    crit_low <- qf(alpha, df1 = df1, df2 = df2)
    p_val <- pf(stat, df1, df2)
    .test_decision(stat, crit_low, Inf, p_val, alpha)
  } else if (alternative == "greater") {
    crit_high <- qf(1 - alpha, df1 = df1, df2 = df2)
    p_val <- pf(stat, df1, df2, lower.tail = FALSE)
    .test_decision(stat, -Inf, crit_high, p_val, alpha)
  }
}

# 4F. Test for Equality of Two Proportions (p1 = p2)
my_test_diff_proportions <- function(p1_hat, p2_hat, n1, n2, alpha = 0.05,
                                     alternative = "two.sided") {
  se <- sqrt((p1_hat * (1 - p1_hat) / n1) + (p2_hat * (1 - p2_hat) / n2))
  stat <- (p1_hat - p2_hat) / se
  
  if (alternative == "two.sided") {
    crit <- qnorm(1 - alpha / 2)
    p_val <- 2 * pnorm(-abs(stat))
    .test_decision(stat, -crit, crit, p_val, alpha)
  } else if (alternative == "less") {
    crit <- qnorm(alpha)
    p_val <- pnorm(stat)
    .test_decision(stat, crit, Inf, p_val, alpha)
  } else if (alternative == "greater") {
    crit <- qnorm(1 - alpha)
    p_val <- pnorm(stat, lower.tail = FALSE)
    .test_decision(stat, -Inf, crit, p_val, alpha)
  }
}

# 5. NON-PARAMETRIC CHI-SQUARE TESTS (Goodness-of-Fit & Independence)

# 5A. Chi-Square Goodness of Fit Test
# Automatically groups adjacent classes with expected frequency < 5 if combine = TRUE
my_chisq_gof <- function(observed, expected_probs, estimated_params = 0,
                         alpha = 0.05, combine = TRUE) {
  n <- sum(observed)
  expected <- n * expected_probs
  
  # Combine adjacent classes where expected frequency < 5 (Slide p. 68)
  if (combine) {
    obs_c <- numeric()
    exp_c <- numeric()
    curr_o <- 0
    curr_e <- 0
    
    for (i in seq_along(expected)) {
      curr_o <- curr_o + observed[i]
      curr_e <- curr_e + expected[i]
      if (curr_e >= 5) {
        obs_c <- c(obs_c, curr_o)
        exp_c <- c(exp_c, curr_e)
        curr_o <- 0
        curr_e <- 0
      }
    }
    # Merge any leftover tail < 5 into the last valid class
    if (curr_e > 0 && length(exp_c) > 0) {
      obs_c[length(obs_c)] <- obs_c[length(obs_c)] + curr_o
      exp_c[length(exp_c)] <- exp_c[length(exp_c)] + curr_e
    }
    observed <- obs_c
    expected <- exp_c
  }
  
  k <- length(observed)
  df <- k - estimated_params - 1
  stat <- sum((observed - expected)^2 / expected)
  crit <- qchisq(1 - alpha, df = df)
  p_val <- pchisq(stat, df = df, lower.tail = FALSE)
  
  list(
    statistic = stat,
    critical_value = crit,
    df = df,
    p_value = p_val,
    grouped_observed = observed,
    grouped_expected = expected,
    decision = ifelse(stat >= crit, "Reject H0", "Accept H0")
  )
}

# 5B. Chi-Square Test of Independence (Contingency Table Matrix)
my_chisq_independence <- function(obs_matrix, alpha = 0.05) {
  n <- sum(obs_matrix)
  row_totals <- rowSums(obs_matrix)
  col_totals <- colSums(obs_matrix)
  
  expected_matrix <- outer(row_totals, col_totals) / n
  stat <- sum((obs_matrix - expected_matrix)^2 / expected_matrix)
  
  df <- (nrow(obs_matrix) - 1) * (ncol(obs_matrix) - 1)
  crit <- qchisq(1 - alpha, df = df)
  p_val <- pchisq(stat, df = df, lower.tail = FALSE)
  
  list(
    statistic = stat,
    critical_value = crit,
    df = df,
    p_value = p_val,
    expected_frequencies = expected_matrix,
    decision = ifelse(stat >= crit, "Reject H0 (Dependent)", "Accept H0 (Independent)")
  )
}
