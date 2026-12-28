# STS3409 GA2 | Person 1 | Lizhe Lim
# Source this file for Shiny, or run it with the CSV path and an output directory.

ga2_variables <- c(temperature = "Temperature (deg C)",
                   precipitation = "Precipitation (mm/day)",
                   wind_speed = "Wind speed (m/s)")

ga2_prepare_data <- function(data) {
  if (is.character(data) && length(data) == 1L) {
    data <- read.csv(data, stringsAsFactors = FALSE)
  }
  required <- c("date", names(ga2_variables))
  if (!is.data.frame(data) || !all(required %in% names(data)) || nrow(data) == 0L) {
    stop("Provide a nonempty table with date, temperature, precipitation and wind_speed.")
  }
  data$date <- as.Date(data$date)
  if (anyNA(data$date) || anyDuplicated(data$date)) stop("Dates must be valid and unique.")
  if (!all(vapply(data[names(ga2_variables)], is.numeric, logical(1)))) {
    stop("Climate variables must be numeric.")
  }
  if (any(data$precipitation < 0, na.rm = TRUE) || any(data$wind_speed < 0, na.rm = TRUE)) {
    stop("Precipitation and wind speed must be nonnegative.")
  }
  data <- data[order(data$date), , drop = FALSE]
  data$year <- as.integer(format(data$date, "%Y"))
  data$month <- as.integer(format(data$date, "%m"))
  monsoon <- data$month %in% 5:10
  data$season_group <- factor(ifelse(monsoon, "Monsoon", "Dry"), c("Monsoon", "Dry"))
  data$climate_year <- data$year - as.integer(data$month <= 4L)
  data$decade <- paste0(data$year %/% 10L * 10L, "s")
  row.names(data) <- NULL
  data
}

ga2_period_means <- function(data, variable, grouping = c("season", "decade")) {
  grouping <- match.arg(grouping)
  if (!variable %in% names(ga2_variables)) stop("Select temperature, precipitation or wind_speed.")
  data <- ga2_prepare_data(data)
  if (grouping == "season") {
    period <- data$climate_year
    start <- as.Date(sprintf("%04d-05-01", period))
    end <- as.Date(sprintf("%04d-05-01", period + 1L))
  } else {
    period <- data$year
    start <- as.Date(sprintf("%04d-01-01", period))
    end <- as.Date(sprintf("%04d-01-01", period + 1L))
  }
  days <- as.integer(end - start)
  complete <- ave(is.finite(data[[variable]]), period, FUN = sum) == days
  data <- data[complete, , drop = FALSE]
  if (!nrow(data)) stop("The selected period contains no complete years for this variable.")
  group <- if (grouping == "season") data$season_group else data$decade
  stats::aggregate(list(mean = data[[variable]]),
                   list(year = period[complete], group = group), mean)
}

ga2_run_test <- function(data, variable, grouping = c("season", "decade"),
                         method = c("welch", "classic"), alpha = 0.05) {
  grouping <- match.arg(grouping)
  method <- match.arg(method)
  if (!is.numeric(alpha) || length(alpha) != 1L || !is.finite(alpha) || alpha <= 0 || alpha >= 1) {
    stop("Choose a significance level strictly between zero and one.")
  }
  sample <- ga2_period_means(data, variable, grouping)
  sample <- sample[order(sample$year, sample$group), ]
  if (grouping == "decade") {
    counts <- table(sample$group)
    sample <- sample[sample$group %in% names(counts[counts == 10L]), , drop = FALSE]
    if (length(unique(sample$group)) < 2L) stop("Select at least two complete 10-year decades.")
  }
  groups <- split(sample$mean, sample$group, drop = TRUE)
  summary <- data.frame(group = names(groups), n = lengths(groups),
                        mean = vapply(groups, mean, numeric(1)),
                        sd = vapply(groups, stats::sd, numeric(1)), row.names = NULL)
  pairwise <- data.frame()
  contrast <- data.frame()
  if (grouping == "season") {
    if (nrow(summary) != 2L || min(summary$n) < 3L) stop("Select at least three complete May-April years.")
    differences <- groups[["Monsoon"]] - groups[["Dry"]]
    fit <- stats::t.test(differences, conf.level = 1 - alpha)
    result <- data.frame(test = "Paired t-test: Monsoon minus Dry", statistic = unname(fit$statistic),
                         df1 = unname(fit$parameter), df2 = NA_real_, p_value = fit$p.value)
    contrast <- data.frame(difference = mean(differences),
                           lower = fit$conf.int[1], upper = fit$conf.int[2])
    ordered <- differences
    years <- sample$year[sample$group == "Monsoon"]
  } else {
    if (any(!is.finite(summary$sd) | summary$sd == 0)) {
      stop("Each selected decade needs nonzero variation in annual means.")
    }
    sample$group <- factor(sample$group)
    if (method == "welch") {
      fit <- stats::oneway.test(mean ~ group, data = sample, var.equal = FALSE)
      result <- data.frame(test = "Welch one-way ANOVA", statistic = unname(fit$statistic),
                           df1 = unname(fit$parameter[1]), df2 = unname(fit$parameter[2]),
                           p_value = fit$p.value)
      contrasts <- combn(names(groups), 2, simplify = FALSE)
      pairwise <- do.call(rbind, lapply(contrasts, function(pair) {
        f <- stats::t.test(groups[[pair[2]]], groups[[pair[1]]], var.equal = FALSE)
        data.frame(comparison = paste(pair[2], "-", pair[1]),
                   difference = mean(groups[[pair[2]]]) - mean(groups[[pair[1]]]),
                   statistic = unname(f$statistic), df = unname(f$parameter), p_value = f$p.value)
      }))
      pairwise$p_adjusted <- stats::p.adjust(pairwise$p_value, method = "holm")
      pairwise$method <- "Pairwise Welch t-tests, Holm adjustment"
    } else {
      fit <- stats::aov(mean ~ group, data = sample)
      a <- summary(fit)[[1]]
      result <- data.frame(test = "Classical one-way ANOVA", statistic = a[["F value"]][1],
                           df1 = a[["Df"]][1], df2 = a[["Df"]][2], p_value = a[["Pr(>F)"]][1])
      post <- stats::TukeyHSD(fit, conf.level = 1 - alpha)$group
      pairwise <- data.frame(comparison = rownames(post), difference = post[, "diff"],
                             lower = post[, "lwr"], upper = post[, "upr"],
                             p_adjusted = post[, "p adj"], method = "Tukey HSD",
                             row.names = NULL)
    }
    centre <- setNames(summary$mean, summary$group)
    ordered <- sample$mean - centre[as.character(sample$group)]
    years <- sample$year
  }
  adjacent <- diff(years) == 1L
  x <- head(ordered, -1L)[adjacent]
  y <- tail(ordered, -1L)[adjacent]
  lag1 <- if (length(x) >= 3L && sd(x) > 0 && sd(y) > 0) stats::cor(x, y) else NA_real_
  list(test = transform(result, variable = variable, grouping = grouping, alpha = alpha),
       groups = summary, contrast = contrast, posthoc = pairwise,
       diagnostics = data.frame(lag1 = lag1, adjacent_pairs = length(x)), annual_values = sample)
}

ga2_event_windows <- function(data, events) {
  data <- ga2_prepare_data(data)
  if (!all(c("event", "start", "end", "source") %in% names(events))) {
    stop("Events need event, start, end and source columns.")
  }
  rain <- data$precipitation
  threshold <- as.numeric(stats::quantile(rain, .99, na.rm = TRUE))
  do.call(rbind, lapply(seq_len(nrow(events)), function(i) {
    start <- as.Date(events$start[i]); end <- as.Date(events$end[i])
    if (is.na(start) || is.na(end) || end < start) stop("Invalid event window.")
    window <- data[data$date >= start & data$date <= end & is.finite(rain), ]
    if (!nrow(window)) stop("An event window has no valid rainfall data.")
    peak <- window[which.max(window$precipitation), ]
    data.frame(events[i, ], peak_date = peak$date, peak_mm_day = peak$precipitation,
               window_total_mm = if (nrow(window) == as.integer(end - start) + 1L) {
                 sum(window$precipitation)
               } else NA_real_,
               record_percentile = 100 * mean(rain <= peak$precipitation, na.rm = TRUE),
               daily_q99_mm = threshold, days_above_q99 = sum(window$precipitation > threshold),
               days_present = nrow(window), row.names = NULL)
  }))
}

ga2_export <- function(data_path, event_path, output_dir) {
  data <- ga2_prepare_data(data_path)
  dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
  write_out <- function(value, name) {
    write.csv(value, file.path(output_dir, paste0(name, ".csv")), row.names = FALSE, na = "")
  }
  bind <- function(results, field) {
    do.call(rbind, Map(function(a, variable) {
      u <- a[[field]]
      if (!nrow(u)) return(NULL)
      data.frame(variable = variable, u, row.names = NULL)
    }, results, names(results)))
  }
  variables <- names(ga2_variables)
  season <- setNames(lapply(variables, function(x) ga2_run_test(data, x, "season")), variables)
  decade <- setNames(lapply(variables, function(x) ga2_run_test(data, x, "decade")), variables)
  classic <- setNames(lapply(variables, function(x) ga2_run_test(data, x, "decade", "classic")),
                      variables)
  tests <- function(results) {
    table <- do.call(rbind, lapply(results, function(x) x$test))
    table$p_holm_across_variables <- stats::p.adjust(table$p_value, method = "holm")
    table
  }
  write_out(data, "hanoi_climate_grouped")
  write_out(tests(season), "season_tests")
  write_out(bind(season, "contrast"), "season_contrasts")
  write_out(bind(season, "groups"), "season_groups")
  write_out(bind(season, "diagnostics"), "season_diagnostics")
  write_out(tests(decade), "decade_welch_tests")
  write_out(bind(decade, "groups"), "decade_groups")
  write_out(bind(decade, "posthoc"), "decade_holm_pairs")
  write_out(bind(decade, "diagnostics"), "decade_diagnostics")
  write_out(tests(classic), "decade_classic_tests")
  write_out(bind(classic, "posthoc"), "decade_tukey_pairs")
  events <- read.csv(event_path, stringsAsFactors = FALSE)
  write_out(ga2_event_windows(data, events), "historical_event_matches")
  invisible(list(season = season, decade = decade, classic = classic))
}

if (sys.nframe() == 0L) {
  args <- commandArgs(trailingOnly = TRUE)
  if (length(args) != 3L) {
    stop("Usage: Rscript person1_anova.R data/hanoi_climate_daily.csv data/historical_events.csv results/")
  }
  ga2_export(args[1], args[2], args[3])
}

