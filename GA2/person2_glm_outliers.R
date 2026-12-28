# ==============================================================================
# STS3409: Computational Statistics - Group Assignment 2
# Person 2: GLMs & Multivariate Outlier Detection Engine
# Dataset: Hanoi, Vietnam Daily Climate Indicators (1950 - 2014)
# ==============================================================================

# ------------------------------------------------------------------------------
# 1. General Linear Models (GLMs) Engine
# ------------------------------------------------------------------------------
fit_climate_glms <- function(d) {
  # Extract year & ensure season is a factor
  if (!"year" %in% names(d)) {
    if ("date" %in% names(d)) {
      d$year <- as.numeric(format(as.Date(d$date), "%Y"))
    } else {
      d$year <- seq_len(nrow(d))
    }
  }
  if (!"season" %in% names(d)) {
    d$season <- factor("All")
  } else {
    d$season <- as.factor(d$season)
  }
  
  # Model 1: Temperature ~ Year + Season (Gaussian, identity link)
  m_temp <- glm(
    temperature ~ year + season,
    data = d,
    family = gaussian(link = "identity")
  )
  
  # Model 2: Wet-Day Precipitation ~ Year + Season + Wind Speed (Gamma, log link)
  d_wet <- subset(d, precipitation > 0)
  m_precip <- glm(
    precipitation ~ year + season + wind_speed,
    data = d_wet,
    family = Gamma(link = "log")
  )
  
  # Model 3: Annual Extreme Rain Days (> 20 mm/day) ~ Year (Poisson, log link)
  annual_ext <- aggregate(
    precipitation ~ year,
    data = d,
    FUN = function(x) sum(x > 20, na.rm = TRUE)
  )
  names(annual_ext)[2] <- "extreme_days"
  m_extreme <- glm(
    extreme_days ~ year,
    data = annual_ext,
    family = poisson(link = "log")
  )
  
  list(
    temp_glm = m_temp,
    precip_glm = m_precip,
    extreme_glm = m_extreme,
    d_wet = d_wet,
    annual_ext = annual_ext
  )
}

# Helper to extract clean coefficient summary table from a GLM
extract_glm_table <- function(model, model_name) {
  sm <- summary(model)$coefficients
  data.frame(
    model = model_name,
    term = rownames(sm),
    estimate = sm[, 1],
    std_error = sm[, 2],
    stat_value = sm[, 3],
    p_value = sm[, 4],
    aic = AIC(model),
    deviance = model$deviance,
    df_residual = model$df.residual,
    row.names = NULL
  )
}

# ------------------------------------------------------------------------------
# 2. Outlier Detection Algorithms (Univariate, Multivariate & Model-Based)
# ------------------------------------------------------------------------------

# Univariate Z-score and IQR
detect_univariate_outliers <- function(x, z_thresh = 3, iqr_mult = 1.5) {
  # Z-score
  z <- (x - mean(x, na.rm = TRUE)) / sd(x, na.rm = TRUE)
  flag_z <- abs(z) > z_thresh
  
  # IQR
  q1 <- quantile(x, 0.25, na.rm = TRUE)
  q3 <- quantile(x, 0.75, na.rm = TRUE)
  iqr_val <- q3 - q1
  flag_iqr <- x < (q1 - iqr_mult * iqr_val) | x > (q3 + iqr_mult * iqr_val)
  
  list(
    z_score = z,
    is_z_outlier = flag_z,
    is_iqr_outlier = flag_iqr,
    n_z = sum(flag_z, na.rm = TRUE),
    n_iqr = sum(flag_iqr, na.rm = TRUE)
  )
}

# Multivariate Mahalanobis Distance (Temperature, Precipitation, Wind Speed)
detect_mahalanobis_outliers <- function(d, vars = c("temperature", "precipitation", "wind_speed"), alpha = 0.01) {
  mat <- as.matrix(d[, vars])
  valid <- complete.cases(mat)
  mat_clean <- mat[valid, ]
  
  center <- colMeans(mat_clean)
  cov_mat <- cov(mat_clean)
  d2 <- mahalanobis(mat_clean, center = center, cov = cov_mat)
  
  # Chi-square cutoff
  cutoff <- qchisq(1 - alpha, df = length(vars))
  flags <- d2 > cutoff
  
  out_vec <- rep(NA_real_, nrow(d))
  flag_vec <- rep(FALSE, nrow(d))
  out_vec[valid] <- d2
  flag_vec[valid] <- flags
  
  list(
    mahal_d2 = out_vec,
    cutoff = cutoff,
    is_mahal_outlier = flag_vec,
    n_outliers = sum(flag_vec, na.rm = TRUE)
  )
}

# Model-Based Cook's Distance for GLMs
detect_cooks_outliers <- function(model, mult = 4) {
  cd <- cooks.distance(model)
  n <- length(cd)
  cutoff <- mult / n
  flags <- cd > cutoff
  list(
    cooks_d = cd,
    cutoff = cutoff,
    is_influential = flags,
    n_influential = sum(flags, na.rm = TRUE)
  )
}

# ------------------------------------------------------------------------------
# 3. Full GA2 Benchmark Runner (Saves CSV Tables & Diagnostic Plots)
# ------------------------------------------------------------------------------
run_ga2_analysis <- function(data_path = "output/hanoi_climate_daily.csv") {
  if (!file.exists(data_path)) {
    stop("Cannot find ", data_path, ". Make sure your working directory is STS3409_GA2.")
  }
  dir.create("output/figures", showWarnings = FALSE, recursive = TRUE)
  d <- read.csv(data_path)
  
  # 1. Fit GLMs
  glms <- fit_climate_glms(d)
  glm_summary <- rbind(
    extract_glm_table(glms$temp_glm, "Temp_Gaussian_Identity"),
    extract_glm_table(glms$precip_glm, "Precip_Gamma_Log"),
    extract_glm_table(glms$extreme_glm, "ExtremeDays_Poisson_Log")
  )
  write.csv(glm_summary, "output/glm_results_summary.csv", row.names = FALSE)
  
  # 2. Outlier Detection
  mahal <- detect_mahalanobis_outliers(d, alpha = 0.01)
  temp_uni <- detect_univariate_outliers(d$temperature)
  rain_uni <- detect_univariate_outliers(d$precipitation)
  wind_uni <- detect_univariate_outliers(d$wind_speed)
  
  d$mahal_d2 <- mahal$mahal_d2
  d$is_mahal_outlier <- mahal$is_mahal_outlier
  d$is_temp_z_outlier <- temp_uni$is_z_outlier
  d$is_rain_z_outlier <- rain_uni$is_z_outlier
  d$is_wind_z_outlier <- wind_uni$is_z_outlier
  
  # Save top 100 most extreme multivariate outlier days (for Person 1 historical check!)
  outliers_df <- subset(d, is_mahal_outlier == TRUE)
  outliers_df <- outliers_df[order(-outliers_df$mahal_d2), ]
  write.csv(head(outliers_df, 100), "output/detected_outliers.csv", row.names = FALSE)
  
  # 3. Save Diagnostic Plots (base R high-res PNGs)
  # Gamma GLM diagnostics
  png("output/figures/precip_gamma_glm_diagnostics.png", width = 1200, height = 1000, res = 150)
  par(mfrow = c(2, 2))
  plot(glms$precip_glm)
  dev.off()
  
  # Mahalanobis Distance plot
  png("output/figures/mahalanobis_outliers.png", width = 1200, height = 700, res = 150)
  par(mfrow = c(1, 1))
  plot(d$mahal_d2, pch = 16, cex = 0.4,
       col = ifelse(d$is_mahal_outlier, "red", rgb(0.2, 0.4, 0.7, 0.3)),
       xlab = "Day Index (1950-2014)", ylab = "Mahalanobis Distance Squared (D²)",
       main = paste0("Multivariate Climate Outliers (Cutoff = ", round(mahal$cutoff, 2), ")"))
  abline(h = mahal$cutoff, col = "darkred", lty = 2, lwd = 2)
  legend("topright", legend = c("Normal Day", "Multivariate Outlier"),
         pch = 16, col = c(rgb(0.2, 0.4, 0.7, 0.6), "red"), bty = "n")
  dev.off()
  
  message("Done! Saved:")
  message(" - output/glm_results_summary.csv")
  message(" - output/detected_outliers.csv (Top 100 multivariate outliers)")
  message(" - output/figures/precip_gamma_glm_diagnostics.png")
  message(" - output/figures/mahalanobis_outliers.png")
  
  return(list(glm_summary = glm_summary, n_mahal = mahal$n_outliers))
}
