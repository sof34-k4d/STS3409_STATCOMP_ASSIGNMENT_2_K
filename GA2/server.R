function(input, output, session) {
  
  # FILTER INPUTS
  variable <- reactive({
    req(input$assumption_variable)
    input$assumption_variable
  })
  
  alpha <- reactive({
    req(input$assumption_alpha)
    as.numeric(input$assumption_alpha)
  })
  
  grouping <- reactive({
    req(input$assumption_grouping)
    input$assumption_grouping
  })
  
  
  # FILTER TIME WINDOW
  filtered_data <- reactive({
    
    req(input$assumption_date_range)
    
    d <- climate_data[
      climate_data$date >= input$assumption_date_range[1] &
        climate_data$date <= input$assumption_date_range[2], ]
    
    validate(
      need(nrow(d) > 0,
           "No observations within the selected time window.")
    )
    
    d
  })
  
  
  # PREPARE ASSUMPTION DATA
  assumption_data <- reactive({
    
    d <- tryCatch(
      ga2_period_means(
        filtered_data(),
        variable = variable(),
        grouping = grouping()
      ),
      error = function(e) e
    )
    
    validate(
      need(!inherits(d, "error"),
           "No complete periods within the selected time window.")
    )
    
    # DECADE GROUPING
    if (grouping() == "decade") {
      
      counts <- table(d$group)
      complete_decades <- names(counts[counts == 10])
      
      d <- d[d$group %in% complete_decades, ]
      d$group <- factor(d$group)
      
      validate(
        need(nlevels(d$group) >= 2,
             "At least two complete decades are required.")
      )
      
    }
    
    # SEASONAL GROUPING
    if (grouping() == "season") {
      
      counts <- table(d$year)
      complete_pairs <- names(counts[counts == 2])
      
      d <- d[d$year %in% complete_pairs, ]
      
      validate(
        need(length(unique(d$year)) >= 3,
             "At least three complete climate years are required.")
      )
      
    }
    
    d <- d[order(d$year, d$group), ]
    
    d
  })
  
  
  # PAIRED SEASONAL DIFFERENCES
  seasonal_differences <- reactive({
    
    d <- assumption_data()
    
    monsoon <- d[d$group == "Monsoon", c("year", "mean")]
    dry <- d[d$group == "Dry", c("year", "mean")]
    
    paired <- merge(
      monsoon,
      dry,
      by = "year",
      suffixes = c("_monsoon", "_dry")
    )
    
    paired <- paired[order(paired$year), ]
    
    paired$difference <- paired$mean_monsoon - paired$mean_dry
    
    paired
  })
  
  
  # ANOVA MODEL
  assumption_model <- reactive({
    
    req(grouping() == "decade")
    
    aov(mean ~ group, data = assumption_data())
    
  })
  
  
  # RESIDUALS OR PAIRED DIFFERENCES
  assumption_residuals <- reactive({
    
    if (grouping() == "decade") {
      
      r <- residuals(assumption_model())
      
    } else {
      
      r <- seasonal_differences()$difference
      
    }
    
    validate(
      need(length(r) >= 3,
           "Insufficient observations."),
      need(is.finite(sd(r)) && sd(r) > 0,
           "Insufficient variation.")
    )
    
    r
  })
  
  
  # NORMALITY: Q-Q PLOT
  output$qq_plot <- renderPlotly({
    
    r <- assumption_residuals()
    
    qq <- qqnorm(r, plot.it = FALSE)
    
    qq_data <- data.frame(
      theoretical = qq$x,
      sample = qq$y
    )
    
    # REFERENCE LINE
    sample_q <- quantile(r, c(0.25, 0.75))
    theoretical_q <- qnorm(c(0.25, 0.75))
    
    slope <- diff(sample_q) / diff(theoretical_q)
    intercept <- sample_q[1] - slope * theoretical_q[1]
    
    plot_title <- if (grouping() == "decade") {
      "Normal Q-Q Plot of Residuals"
    } else {
      "Normal Q-Q Plot of Paired Differences"
    }
    
    p <- ggplot(qq_data, aes(x = theoretical, y = sample)) +
      geom_point(
        colour = "#234E46",
        alpha = 0.7
      ) +
      geom_abline(
        slope = slope,
        intercept = intercept,
        colour = "#DA251D",
        linetype = "dashed"
      ) +
      labs(
        title = plot_title,
        x = "Theoretical Quantiles",
        y = "Sample Quantiles"
      ) +
      theme_minimal()
    
    ggplotly(p)
  })
  
  
  # NORMALITY: SHAPIRO-WILK TEST
  output$shapiro_test <- renderTable({
    
    r <- assumption_residuals()
    
    validate(
      need(length(r) >= 3 && length(r) <= 5000,
           "Shapiro-Wilk requires 3 to 5000 observations.")
    )
    
    test <- shapiro.test(r)
    
    data.frame(
      Test = "Shapiro-Wilk",
      Statistic = unname(test$statistic),
      `P-value` = signif(test$p.value, 4),
      Alpha = alpha(),
      Conclusion = ifelse(
        test$p.value <= alpha(),
        "Evidence of non-normality",
        "No significant evidence of non-normality"
      ),
      check.names = FALSE
    )
    
  }, digits = 4)
  
  
  # INDEPENDENCE: CHECK TIME SPACING
  independence_residuals <- reactive({
    
    r <- assumption_residuals()
    
    if (grouping() == "decade") {
      
      years <- assumption_data()$year
      
    } else {
      
      years <- seasonal_differences()$year
      
    }
    
    validate(
      need(all(diff(years) == 1),
           "Consecutive annual observations are required.")
    )
    
    r
  })
  
  
  # INDEPENDENCE: ACF PLOT
  output$acf_plot <- renderPlotly({
    
    r <- independence_residuals()
    
    acf_result <- acf(r, plot = FALSE)
    
    acf_data <- data.frame(
      lag = as.numeric(acf_result$lag),
      correlation = as.numeric(acf_result$acf)
    )
    
    acf_data <- acf_data[acf_data$lag > 0, ]
    
    bound <- qnorm(1 - alpha() / 2) / sqrt(length(r))
    
    plot_title <- if (grouping() == "decade") {
      "Autocorrelation of Residuals"
    } else {
      "Autocorrelation of Paired Differences"
    }
    
    p <- ggplot(acf_data, aes(x = lag, y = correlation)) +
      geom_segment(
        aes(xend = lag, yend = 0),
        colour = "#234E46",
        linewidth = 0.8
      ) +
      geom_hline(
        yintercept = 0
      ) +
      geom_hline(
        yintercept = c(-bound, bound),
        colour = "#DA251D",
        linetype = "dashed"
      ) +
      labs(
        title = plot_title,
        x = "Lag (Years)",
        y = "Autocorrelation"
      ) +
      theme_minimal()
    
    ggplotly(p)
  })
  
  
  # INDEPENDENCE: LJUNG-BOX TEST
  output$ljung_test <- renderTable({
    
    r <- independence_residuals()
    
    lag <- max(1, min(10, floor(length(r) / 5)))
    
    test <- Box.test(
      r,
      lag = lag,
      type = "Ljung-Box"
    )
    
    data.frame(
      Test = "Ljung-Box",
      Statistic = unname(test$statistic),
      DF = unname(test$parameter),
      Lag = lag,
      `P-value` = signif(test$p.value, 4),
      Alpha = alpha(),
      Conclusion = ifelse(
        test$p.value <= alpha(),
        "Evidence of autocorrelation",
        "No significant autocorrelation detected"
      ),
      check.names = FALSE
    )
    
  }, digits = 4)
  
  
  # HOMOGENEITY OF VARIANCE: BOXPLOT
  output$variance_plot <- renderPlotly({
    
    d <- assumption_data()
    
    plot_title <- if (grouping() == "decade") {
      "Annual Means by Decade"
    } else {
      "Seasonal Means by Group"
    }
    
    group_label <- if (grouping() == "decade") {
      "Decade"
    } else {
      "Season"
    }
    
    variable_label <- switch(
      variable(),
      temperature = "Temperature (°C)",
      precipitation = "Precipitation (mm/day)",
      wind_speed = "Wind Speed (m/s)"
    )
    
    p <- ggplot(d, aes(x = group, y = mean)) +
      geom_boxplot(
        fill = "#52734D",
        alpha = 0.6,
        outlier.colour = "#DA251D"
      ) +
      labs(
        title = plot_title,
        x = group_label,
        y = variable_label
      ) +
      theme_minimal()
    
    ggplotly(p)
  })
  
  
  # HOMOGENEITY OF VARIANCE: LEVENE'S TEST
  output$levene_test <- renderTable({
    
    # EQUAL VARIANCE IS NOT REQUIRED FOR PAIRED T-TEST
    if (grouping() == "season") {
      
      return(
        data.frame(
          Test = "Levene's Test",
          Conclusion = paste(
            "Not required.",
            "The seasonal comparison uses a paired t-test."
          )
        )
      )
      
    }
    
    d <- assumption_data()
    
    test <- car::leveneTest(
      mean ~ group,
      data = d,
      center = median
    )
    
    p_value <- test[1, "Pr(>F)"]
    
    data.frame(
      Test = "Levene's Test",
      Statistic = test[1, "F value"],
      DF1 = test[1, "Df"],
      DF2 = test[2, "Df"],
      `P-value` = signif(p_value, 4),
      Alpha = alpha(),
      Conclusion = ifelse(
        p_value <= alpha(),
        "Evidence of unequal variances",
        "No significant evidence of unequal variances"
      ),
      check.names = FALSE
    )
    
  }, digits = 4)
  
  # INTERACTION PLOT
  output$interaction_plot <- renderPlotly({
    
    req(input$interaction_x,
        input$interaction_trace)
    
    validate(
      need(input$interaction_x != input$interaction_trace,
           "Please select two different factors.")
    )
    
    # PREPARE SEASONAL MEANS
    d <- ga2_period_means(
      filtered_data(),
      variable = variable(),
      grouping = "season"
    )
    
    # DEFINE FACTORS
    d$decade <- factor(paste0(d$year %/% 10 * 10, "s"))
    d$season_group <- factor(d$group)
    
    # CALCULATE GROUP MEANS
    interaction_data <- aggregate(
      mean ~ decade + season_group,
      data = d,
      FUN = mean
    )
    
    # AXIS LABELS
    factor_labels <- c(
      decade = "Decade",
      season_group = "Season"
    )
    
    variable_label <- switch(
      variable(),
      temperature = "Temperature (°C)",
      precipitation = "Precipitation (mm/day)",
      wind_speed = "Wind Speed (m/s)"
    )
    
    # GENERATE INTERACTION PLOT
    p <- ggplot(
      interaction_data,
      aes(
        x = .data[[input$interaction_x]],
        y = mean,
        colour = .data[[input$interaction_trace]],
        group = .data[[input$interaction_trace]]
      )
    ) +
      geom_point(size = 3) +
      geom_line(linewidth = 1) +
      scale_colour_viridis_d() +
      labs(
        title = "Interaction Between Decade and Season",
        x = factor_labels[[input$interaction_x]],
        y = paste("Mean", variable_label),
        colour = factor_labels[[input$interaction_trace]]
      ) +
      theme_minimal()
    
    ggplotly(p)
  })
  
  # ==================================================
  # ANOVA ENGINE
  # ==================================================
  
  
  # ACTIVE FILTERS
  output$anova_filters <- renderTable({
    
    data.frame(
      Filter = c(
        "Climate Variable",
        "Grouping",
        "Confidence Level",
        "Start Date",
        "End Date"
      ),
      
      Selection = c(
        switch(
          variable(),
          temperature = "Temperature",
          precipitation = "Precipitation",
          wind_speed = "Wind Speed"
        ),
        
        ifelse(
          grouping() == "decade",
          "Decade",
          "Monsoon / Dry Season"
        ),
        
        paste0((1 - alpha()) * 100, "%"),
        as.character(input$assumption_date_range[1]),
        as.character(input$assumption_date_range[2])
      )
    )
    
  })
  
  
  # RUN STATISTICAL TEST
  anova_analysis <- reactive({
    
    method <- if (grouping() == "decade") {
      
      req(input$anova_method)
      input$anova_method
      
    } else {
      
      "classic"
      
    }
    
    result <- tryCatch(
      
      ga2_run_test(
        data = filtered_data(),
        variable = variable(),
        grouping = grouping(),
        method = method,
        alpha = alpha()
      ),
      
      error = function(e) e
    )
    
    validate(
      need(
        !inherits(result, "error"),
        if (inherits(result, "error")) {
          conditionMessage(result)
        } else {
          ""
        }
      )
    )
    
    result
  })
  
  
  # HYPOTHESES
  output$anova_hypotheses <- renderUI({
    
    if (grouping() == "decade") {
      
      tagList(
        p(strong("H\u2080: "), "All decade means are equal."),
        p(strong("H\u2081: "), "At least one decade mean differs.")
      )
      
    } else {
      
      tagList(
        p(strong("H\u2080: "),
          "The mean paired difference between Monsoon and Dry seasons is zero."),
        
        p(strong("H\u2081: "),
          "The mean paired difference between Monsoon and Dry seasons is not zero.")
      )
      
    }
  })
  
  
  # TEST STATISTIC
  output$anova_statistic <- renderText({
    
    result <- anova_analysis()$test
    
    statistic_label <- ifelse(
      grouping() == "decade",
      "F",
      "t"
    )
    
    paste0(
      statistic_label,
      " = ",
      round(result$statistic, 4)
    )
  })
  
  
  # P-VALUE
  output$anova_pvalue <- renderText({
    
    result <- anova_analysis()$test
    
    format.pval(
      result$p_value,
      digits = 4,
      eps = 0.0001
    )
  })
  
  
  # HYPOTHESIS DECISION
  output$anova_decision <- renderText({
    
    result <- anova_analysis()$test
    
    if (result$p_value <= alpha()) {
      
      "Reject H\u2080"
      
    } else {
      
      "Fail to Reject H\u2080"
      
    }
  })
  
  
  # STATISTICAL TEST RESULTS
  output$anova_results <- renderTable({
    
    result <- anova_analysis()$test
    
    data.frame(
      Test = result$test,
      Statistic = result$statistic,
      DF1 = result$df1,
      DF2 = result$df2,
      
      `P-value` = format.pval(
        result$p_value,
        digits = 4,
        eps = 0.0001
      ),
      
      Alpha = alpha(),
      check.names = FALSE
    )
    
  }, digits = 4, na = "-")
  
  
  # STATISTICAL CONCLUSION
  output$anova_conclusion <- renderText({
    
    result <- anova_analysis()$test
    
    variable_label <- switch(
      variable(),
      temperature = "temperature",
      precipitation = "precipitation",
      wind_speed = "wind speed"
    )
    
    group_label <- ifelse(
      grouping() == "decade",
      "decades",
      "Monsoon and Dry seasons"
    )
    
    if (result$p_value <= alpha()) {
      
      paste0(
        "At the ", alpha() * 100,
        "% significance level, there is sufficient evidence ",
        "of a difference in mean ", variable_label,
        " across the selected ", group_label,
        ". The null hypothesis is rejected."
      )
      
    } else {
      
      paste0(
        "At the ", alpha() * 100,
        "% significance level, there is insufficient evidence ",
        "of a difference in mean ", variable_label,
        " across the selected ", group_label,
        ". We fail to reject the null hypothesis."
      )
      
    }
  })
  
  
  # ==================================================
  # DESCRIPTIVE STATISTICS
  # ==================================================
  
  
  # GROUP SUMMARY TABLE
  output$anova_summary <- renderTable({
    
    d <- anova_analysis()$groups
    
    data.frame(
      Group = d$group,
      `Sample Size` = d$n,
      Mean = d$mean,
      `Standard Deviation` = d$sd,
      check.names = FALSE
    )
    
  }, digits = 4)
  
  
  # COMPARISON OF GROUP MEANS
  output$anova_means_plot <- renderPlotly({
    
    d <- anova_analysis()$groups
    
    # STANDARD ERROR
    d$se <- d$sd / sqrt(d$n)
    
    # CONFIDENCE INTERVAL
    d$critical <- qt(
      1 - alpha() / 2,
      df = d$n - 1
    )
    
    d$lower <- d$mean - d$critical * d$se
    d$upper <- d$mean + d$critical * d$se
    
    variable_label <- switch(
      variable(),
      temperature = "Temperature (°C)",
      precipitation = "Precipitation (mm/day)",
      wind_speed = "Wind Speed (m/s)"
    )
    
    group_label <- ifelse(
      grouping() == "decade",
      "Decade",
      "Season"
    )
    
    p <- ggplot(d, aes(x = group, y = mean)) +
      
      geom_point(
        colour = "#234E46",
        size = 4
      ) +
      
      geom_errorbar(
        aes(ymin = lower, ymax = upper),
        width = 0.2,
        colour = "#DA251D",
        linewidth = 0.8
      ) +
      
      labs(
        title = paste0(
          "Group Means with ",
          (1 - alpha()) * 100,
          "% Confidence Intervals"
        ),
        x = group_label,
        y = variable_label
      ) +
      
      theme_minimal()
    
    ggplotly(p)
  })
  
  
  # ==================================================
  # POST-HOC ANALYSIS
  # ==================================================
  
  
  # POST-HOC METHOD
  output$anova_posthoc_method <- renderText({
    
    result <- anova_analysis()
    
    if (grouping() == "season") {
      
      return(
        "Post-hoc analysis is not required for a paired t-test."
      )
      
    }
    
    if (input$anova_method == "classic") {
      
      "Tukey's Honestly Significant Difference (HSD)"
      
    } else {
      
      "Pairwise Welch t-tests with Holm adjustment"
      
    }
  })
  
  
  # POST-HOC COMPARISONS
  output$anova_posthoc <- renderTable({
    
    result <- anova_analysis()
    
    if (grouping() == "season") {
      
      return(
        data.frame(
          Message = "Only two paired groups are being compared."
        )
      )
      
    }
    
    d <- result$posthoc
    
    validate(
      need(!is.null(d) && nrow(d) > 0,
           "No post-hoc comparisons available.")
    )
    
    d$Decision <- ifelse(
      d$p_adjusted <= alpha(),
      "Significant",
      "Not Significant"
    )
    
    d$p_adjusted <- format.pval(
      d$p_adjusted,
      digits = 4,
      eps = 0.0001
    )
    
    if ("p_value" %in% names(d)) {
      
      d$p_value <- format.pval(
        d$p_value,
        digits = 4,
        eps = 0.0001
      )
      
    }
    
    d
    
  }, digits = 4)
  
  # ==================================================
  # OUTLIER DETECTION
  # ==================================================
  
  
  # VARIABLE LABELS
  outlier_labels <- c(
    temperature = "Temperature (°C)",
    precipitation = "Precipitation (mm/day)",
    wind_speed = "Wind Speed (m/s)"
  )
  
  
  # FILTER DAILY CLIMATE DATA
  outlier_data <- reactive({
    
    req(input$outlier_date_range)
    
    d <- climate_data[
      climate_data$date >= input$outlier_date_range[1] &
        climate_data$date <= input$outlier_date_range[2], ]
    
    d <- d[order(d$date), ]
    
    # REMOVE NON-FINITE OBSERVATIONS
    variables <- names(outlier_labels)
    
    d <- d[
      Reduce(`&`, lapply(d[variables], is.finite)), ]
    
    validate(
      need(nrow(d) >= 4,
           "Insufficient observations within the selected time window.")
    )
    
    # UNIQUE OBSERVATION IDENTIFIER
    d$id <- as.character(d$date)
    
    d
  })
  
  
  # OUTLIER DETECTION
  outlier_analysis <- reactive({
    
    req(input$outlier_method)
    
    d <- outlier_data()
    method <- input$outlier_method
    
    lower <- NA_real_
    upper <- NA_real_
    cutoff <- NA_real_
    
    
    # Z-SCORE DETECTION
    if (method == "zscore") {
      
      req(input$outlier_variable,
          input$outlier_z_threshold)
      
      x <- d[[input$outlier_variable]]
      
      validate(
        need(is.finite(sd(x)) && sd(x) > 0,
             "Insufficient variation in the selected variable.")
      )
      
      result <- detect_univariate_outliers(
        x,
        z_thresh = input$outlier_z_threshold
      )
      
      d$score <- result$z_score
      d$is_outlier <- result$is_z_outlier
      
      cutoff <- input$outlier_z_threshold
      
      lower <- mean(x) - cutoff * sd(x)
      upper <- mean(x) + cutoff * sd(x)
      
    }
    
    
    # IQR DETECTION
    if (method == "iqr") {
      
      req(input$outlier_variable,
          input$outlier_iqr_multiplier)
      
      x <- d[[input$outlier_variable]]
      
      validate(
        need(sd(x) > 0,
             "Insufficient variation in the selected variable.")
      )
      
      result <- detect_univariate_outliers(
        x,
        iqr_mult = input$outlier_iqr_multiplier
      )
      
      q1 <- unname(quantile(x, 0.25))
      q3 <- unname(quantile(x, 0.75))
      
      iqr_value <- q3 - q1
      
      validate(
        need(iqr_value > 0,
             "The selected variable has an IQR of zero.")
      )
      
      lower <- q1 - input$outlier_iqr_multiplier * iqr_value
      upper <- q3 + input$outlier_iqr_multiplier * iqr_value
      
      d$score <- pmax(lower - x, x - upper, 0)
      d$is_outlier <- result$is_iqr_outlier
      
    }
    
    
    # MAHALANOBIS DISTANCE DETECTION
    if (method == "mahalanobis") {
      
      req(input$outlier_mahal_alpha)
      
      variables <- names(outlier_labels)
      
      covariance <- cov(d[variables])
      
      validate(
        need(
          qr(covariance)$rank == length(variables),
          "The covariance matrix is singular."
        )
      )
      
      result <- detect_mahalanobis_outliers(
        d,
        vars = variables,
        alpha = as.numeric(input$outlier_mahal_alpha)
      )
      
      d$score <- result$mahal_d2
      d$is_outlier <- result$is_mahal_outlier
      
      cutoff <- result$cutoff
      
    }
    
    
    # OUTLIER STATUS
    d$status <- factor(
      ifelse(
        d$is_outlier,
        "Outlier",
        "Not Flagged"
      ),
      levels = c("Not Flagged", "Outlier")
    )
    
    
    # RETURN DETECTION RESULTS
    list(
      data = d,
      method = method,
      lower = lower,
      upper = upper,
      cutoff = cutoff
    )
  })
  
  # ==================================================
  # DETECTION RESULTS
  # ==================================================
  
  
  # TOTAL OBSERVATIONS
  output$outlier_total <- renderText({
    
    d <- outlier_analysis()$data
    
    format(nrow(d), big.mark = ",")
  })
  
  
  # TOTAL OUTLIERS
  output$outlier_count <- renderText({
    
    d <- outlier_analysis()$data
    
    format(sum(d$is_outlier), big.mark = ",")
  })
  
  
  # OUTLIER PERCENTAGE
  output$outlier_percentage <- renderText({
    
    d <- outlier_analysis()$data
    
    percentage <- mean(d$is_outlier) * 100
    
    paste0(round(percentage, 2), "%")
  })
  
  
  # DETECTION THRESHOLD
  output$outlier_threshold <- renderTable({
    
    result <- outlier_analysis()
    
    
    if (result$method == "zscore") {
      
      data.frame(
        Method = "Z-score",
        Threshold = result$cutoff,
        `Lower Bound` = result$lower,
        `Upper Bound` = result$upper,
        check.names = FALSE
      )
      
    } else if (result$method == "iqr") {
      
      data.frame(
        Method = "IQR",
        Multiplier = input$outlier_iqr_multiplier,
        `Lower Fence` = result$lower,
        `Upper Fence` = result$upper,
        check.names = FALSE
      )
      
    } else {
      
      data.frame(
        Method = "Mahalanobis Distance",
        `Confidence Level` = paste0(
          (1 - as.numeric(input$outlier_mahal_alpha)) * 100,
          "%"
        ),
        DF = 3,
        `Squared Distance Cutoff` = result$cutoff,
        check.names = FALSE
      )
      
    }
    
  }, digits = 4)
  
  # OUTLIER DETECTION PLOT
  output$outlier_detection_plot <- renderPlotly({
    
    result <- outlier_analysis()
    d <- result$data
    
    
    # MAHALANOBIS DISTANCE
    if (result$method == "mahalanobis") {
      
      d$plot_value <- d$score
      
      plot_title <- "Mahalanobis Distance Over Time"
      y_label <- "Squared Mahalanobis Distance"
      
      boundaries <- result$cutoff
      
    } else {
      
      d$plot_value <- d[[input$outlier_variable]]
      
      plot_title <- ifelse(
        result$method == "zscore",
        "Z-score Outlier Detection",
        "IQR Outlier Detection"
      )
      
      y_label <- outlier_labels[[input$outlier_variable]]
      
      boundaries <- c(result$lower, result$upper)
      
    }
    
    
    # GENERATE PLOT
    p <- ggplot(
      d,
      aes(
        x = date,
        y = plot_value,
        colour = status
      )
    ) +
      
      geom_point(
        size = 1.2,
        alpha = 0.6
      ) +
      
      geom_hline(
        yintercept = boundaries,
        colour = "#DA251D",
        linetype = "dashed",
        linewidth = 0.7
      ) +
      
      scale_colour_manual(
        values = c(
          "Not Flagged" = "#234E46",
          "Outlier" = "#DA251D"
        ),
        drop = FALSE
      ) +
      
      labs(
        title = plot_title,
        x = "Date",
        y = y_label,
        colour = "Status"
      ) +
      
      theme_minimal()
    
    plotly::toWebGL(ggplotly(p))
  })
  
  # ==================================================
  # GRAPHICAL ANALYSIS
  # ==================================================
  
  
  # INTERACTIVE BOXPLOT
  output$outlier_boxplot <- renderPlotly({
    
    result <- outlier_analysis()
    d <- result$data
    
    
    # SELECT VARIABLES
    if (result$method == "mahalanobis") {
      
      variables <- names(outlier_labels)
      
    } else {
      
      variables <- input$outlier_variable
      
    }
    
    
    # PREPARE BOXPLOT DATA
    box_data <- do.call(
      rbind,
      lapply(variables, function(v) {
        
        data.frame(
          variable = outlier_labels[[v]],
          value = d[[v]],
          status = d$status
        )
        
      })
    )
    
    
    # GENERATE BOXPLOT
    p <- ggplot(
      box_data,
      aes(x = variable, y = value)
    ) +
      
      geom_boxplot(
        fill = "#52734D",
        alpha = 0.6,
        outlier.shape = NA
      ) +
      
      geom_point(
        data = box_data[box_data$status == "Outlier", ],
        colour = "#DA251D",
        alpha = 0.5,
        size = 1.5,
        position = position_jitter(
          width = 0.12,
          height = 0,
          seed = 1
        )
      ) +
      
      facet_wrap(
        ~ variable,
        scales = "free",
        nrow = 1
      ) +
      
      labs(
        title = "Distribution of Climate Observations",
        x = NULL,
        y = "Observed Value"
      ) +
      
      theme_minimal() +
      
      theme(
        axis.text.x = element_blank(),
        axis.ticks.x = element_blank()
      )
    
    ggplotly(p)
  })
  
  # INTERACTIVE SCATTERPLOT
  output$outlier_scatterplot <- renderPlotly({
    
    req(input$outlier_scatter_x,
        input$outlier_scatter_y)
    
    validate(
      need(
        input$outlier_scatter_x != input$outlier_scatter_y,
        "Please select two different climate variables."
      )
    )
    
    d <- outlier_analysis()$data
    
    d$x_value <- d[[input$outlier_scatter_x]]
    d$y_value <- d[[input$outlier_scatter_y]]
    
    
    # INTERACTIVE HOVER INFORMATION
    d$hover_text <- paste0(
      "Date: ", d$date,
      "<br>Temperature: ", round(d$temperature, 3),
      "<br>Precipitation: ", round(d$precipitation, 3),
      "<br>Wind Speed: ", round(d$wind_speed, 3),
      "<br>Status: ", d$status
    )
    
    
    # GENERATE SCATTERPLOT
    p <- plot_ly(
      data = d,
      x = ~x_value,
      y = ~y_value,
      key = ~id,
      text = ~hover_text,
      hoverinfo = "text",
      color = ~status,
      colors = c(
        "Not Flagged" = "#234E46",
        "Outlier" = "#DA251D"
      ),
      type = "scattergl",
      mode = "markers",
      marker = list(
        size = 5,
        opacity = 0.6
      ),
      source = "outlier_scatter"
    )
    
    
    # ENABLE BRUSHING
    p <- plotly::layout(
      p,
      title = "Climate Variable Scatterplot",
      dragmode = "select",
      xaxis = list(
        title = outlier_labels[[input$outlier_scatter_x]]
      ),
      yaxis = list(
        title = outlier_labels[[input$outlier_scatter_y]]
      ),
      legend = list(
        title = list(text = "Status")
      )
    )
    
    p <- event_register(p, "plotly_selected")
    p <- event_register(p, "plotly_deselect")
    
    p
  })
  
  # ==================================================
  # INTERACTIVE BRUSHING
  # ==================================================
  
  
  # STORE SELECTED OBSERVATION IDENTIFIERS
  outlier_selected_ids <- reactiveVal(character(0))
  
  
  # RETRIEVE SELECTED POINTS
  observeEvent(
    event_data(
      "plotly_selected",
      source = "outlier_scatter",
      priority = "event"
    ),
    {
      
      selected <- event_data(
        "plotly_selected",
        source = "outlier_scatter"
      )
      
      outlier_selected_ids(
        unique(as.character(selected$key))
      )
      
    },
    ignoreNULL = TRUE
  )
  
  
  # CLEAR SELECTION
  observeEvent(
    event_data(
      "plotly_deselect",
      source = "outlier_scatter",
      priority = "event"
    ),
    {
      
      outlier_selected_ids(character(0))
      
    },
    ignoreNULL = FALSE,
    ignoreInit = TRUE
  )
  
  
  # RESET SELECTION WHEN FILTERS CHANGE
  observeEvent(
    list(
      outlier_analysis(),
      input$outlier_scatter_x,
      input$outlier_scatter_y
    ),
    {
      
      outlier_selected_ids(character(0))
      
    },
    ignoreInit = TRUE
  )
  
  
  # RETRIEVE SELECTED OBSERVATIONS
  outlier_selected_data <- reactive({
    
    d <- outlier_analysis()$data
    
    d[d$id %in% outlier_selected_ids(), ]
  })
  
  
  # NUMBER OF SELECTED OBSERVATIONS
  output$outlier_selected_count <- renderText({
    
    d <- outlier_selected_data()
    
    paste0(
      "Selected Observations: ",
      nrow(d),
      " | Detected Outliers: ",
      sum(d$is_outlier)
    )
  })
  
  
  # SELECTED OBSERVATIONS TABLE
  output$outlier_selected_table <- DT::renderDT({
    
    d <- outlier_selected_data()
    
    selected_table <- data.frame(
      Date = d$date,
      Temperature = round(d$temperature, 4),
      Precipitation = round(d$precipitation, 4),
      `Wind Speed` = round(d$wind_speed, 4),
      Score = round(d$score, 4),
      Status = d$status,
      check.names = FALSE
    )
    
    DT::datatable(
      selected_table,
      rownames = FALSE,
      options = list(
        pageLength = 10,
        scrollX = TRUE
      )
    )
  })
  
  # ==================================================
  # DETECTED OUTLIER RECORDS
  # ==================================================
  
  
  # DETECTED OUTLIERS TABLE
  output$outlier_records <- DT::renderDT({
    
    result <- outlier_analysis()
    d <- result$data
    
    # RETAIN DETECTED OUTLIERS
    d <- d[d$is_outlier, ]
    
    
    # SORT BY OUTLIER SEVERITY
    d <- d[order(abs(d$score), decreasing = TRUE), ]
    
    
    # METHOD-SPECIFIC SCORE LABEL
    score_label <- switch(
      result$method,
      zscore = "Z-score",
      iqr = "Distance Beyond Fence",
      mahalanobis = "Squared Mahalanobis Distance"
    )
    
    
    # PREPARE TABLE
    outlier_table <- data.frame(
      Date = d$date,
      Temperature = round(d$temperature, 4),
      Precipitation = round(d$precipitation, 4),
      `Wind Speed` = round(d$wind_speed, 4),
      Score = round(d$score, 4),
      check.names = FALSE
    )
    
    names(outlier_table)[5] <- score_label
    
    
    # INTERACTIVE DATA TABLE
    DT::datatable(
      outlier_table,
      rownames = FALSE,
      filter = "top",
      options = list(
        pageLength = 15,
        scrollX = TRUE,
        order = list()
      )
    )
  })
  
  # ============================================================
  # GENERALIZED LINEAR MODEL
  # ============================================================
  
  # MODEL SELECTION
  glm_model_name <- reactive({
    req(input$glm_model)
    input$glm_model
  })
  
  # SIGNIFICANCE LEVEL
  glm_alpha <- reactive({
    req(input$glm_alpha)
    as.numeric(input$glm_alpha)
  })
  
  # FILTER CLIMATE DATA
  glm_filtered_data <- reactive({
    
    req(input$glm_date_range)
    
    d <- climate_data[
      climate_data$date >= input$glm_date_range[1] &
        climate_data$date <= input$glm_date_range[2],
    ]
    
    d <- d[order(d$date), ]
    
    variables <- c(
      "temperature",
      "precipitation",
      "wind_speed"
    )
    
    d <- d[
      Reduce(`&`, lapply(d[variables], is.finite)) &
        !is.na(d$season),
    ]
    
    d$season <- droplevels(factor(d$season))
    
    validate(
      need(nrow(d) >= 10, "Insufficient observations."),
      need(
        length(unique(d$year)) >= 2,
        "Select at least two different years."
      )
    )
    
    d
  })
  
  # COMPLETE CALENDAR YEARS
  glm_complete_years <- reactive({
    
    d <- glm_filtered_data()
    
    counts <- table(d$year)
    years <- as.integer(names(counts))
    
    expected_days <- as.integer(
      as.Date(paste0(years + 1, "-01-01")) -
        as.Date(paste0(years, "-01-01"))
    )
    
    years[as.integer(counts) == expected_days]
  })
  
  # FIT CLIMATE MODELS
  glm_models <- reactive({
    
    d <- glm_filtered_data()
    
    result <- tryCatch(
      fit_climate_glms(d),
      error = function(e) e
    )
    
    validate(
      need(
        !inherits(result, "error"),
        if (inherits(result, "error")) {
          conditionMessage(result)
        } else {
          ""
        }
      )
    )
    
    # EXCLUDE INCOMPLETE YEARS FROM POISSON MODEL
    annual <- result$annual_ext
    
    annual <- annual[
      annual$year %in% glm_complete_years(),
    ]
    
    result$annual_ext <- annual
    
    result$extreme_glm <- NULL
    
    if (
      nrow(annual) >= 3 &&
      sum(annual$extreme_days) > 0
    ) {
      
      result$extreme_glm <- glm(
        extreme_days ~ year,
        data = annual,
        family = poisson(link = "log")
      )
    }
    
    result
  })
  
  # SELECT FITTED MODEL
  glm_selected_model <- reactive({
    
    model <- glm_models()[[glm_model_name()]]
    
    validate(
      need(
        !is.null(model),
        "Select at least three complete calendar years with extreme rainfall events."
      ),
      need(
        model$converged,
        "The selected model failed to converge."
      ),
      need(
        model$df.residual > 0,
        "Insufficient residual degrees of freedom."
      ),
      need(
        all(is.finite(coef(model))),
        "The model contains non-estimable coefficients."
      )
    )
    
    model
  })
  
  # ============================================================
  # GLM MODEL SUMMARY
  # ============================================================
  
  # MODEL INFORMATION
  output$glm_information <- renderTable({
    
    model <- glm_selected_model()
    
    data.frame(
      Property = c(
        "Distribution",
        "Link Function",
        "Response",
        "Predictors",
        "Frequency"
      ),
      
      Value = c(
        model$family$family,
        model$family$link,
        all.vars(formula(model))[1],
        paste(
          attr(terms(model), "term.labels"),
          collapse = ", "
        ),
        switch(
          glm_model_name(),
          temp_glm = "Daily",
          precip_glm = "Wet Days Only",
          extreme_glm = "Annual"
        )
      )
    )
    
  }, striped = TRUE, colnames = FALSE)
  
  # AIC
  output$glm_aic <- renderText({
    round(AIC(glm_selected_model()), 2)
  })
  
  # RESIDUAL DEVIANCE
  output$glm_deviance <- renderText({
    round(deviance(glm_selected_model()), 2)
  })
  
  # NUMBER OF OBSERVATIONS
  output$glm_nobs <- renderText({
    format(
      nobs(glm_selected_model()),
      big.mark = ","
    )
  })
  
  # COEFFICIENT STATISTICS
  glm_coefficient_data <- reactive({
    
    model <- glm_selected_model()
    
    d <- extract_glm_table(
      model,
      glm_model_name()
    )
    
    # WALD CONFIDENCE INTERVALS
    critical <- if (model$family$family == "poisson") {
      qnorm(1 - glm_alpha() / 2)
    } else {
      qt(
        1 - glm_alpha() / 2,
        df = model$df.residual
      )
    }
    
    d$lower <- d$estimate - critical * d$std_error
    d$upper <- d$estimate + critical * d$std_error
    
    d$significance <- ifelse(
      d$p_value <= glm_alpha(),
      "Significant",
      "Not Significant"
    )
    
    d
  })
  
  # REGRESSION COEFFICIENT TABLE
  output$glm_coefficients <- renderTable({
    
    d <- glm_coefficient_data()
    
    data.frame(
      Term = d$term,
      Estimate = signif(d$estimate, 5),
      "Std. Error" = signif(d$std_error, 5),
      Statistic = round(d$stat_value, 4),
      "P-value" = format.pval(
        d$p_value,
        digits = 4,
        eps = 0.0001
      ),
      "Lower CI" = signif(d$lower, 5),
      "Upper CI" = signif(d$upper, 5),
      Significance = d$significance,
      check.names = FALSE
    )
    
  }, striped = TRUE, bordered = TRUE)
  
  # STATISTICAL INTERPRETATION
  output$glm_interpretation <- renderUI({
    
    model <- glm_selected_model()
    d <- glm_coefficient_data()
    
    # EXCLUDE INTERCEPT FROM INTERPRETATION
    d <- d[d$term != "(Intercept)", ]
    
    significant <- d[
      d$p_value <= glm_alpha(),
    ]
    
    not_significant <- d[
      d$p_value > glm_alpha(),
    ]
    
    tagList(
      
      p(
        strong("Null Hypothesis: "),
        "The selected regression coefficient is equal to zero."
      ),
      
      p(
        strong("Alternative Hypothesis: "),
        "The selected regression coefficient is not equal to zero."
      ),
      
      p(
        paste0(
          "At the ",
          glm_alpha() * 100,
          "% significance level:"
        )
      ),
      
      p(
        strong("Significant Terms: "),
        if (nrow(significant) > 0) {
          paste(significant$term, collapse = ", ")
        } else {
          "None"
        }
      ),
      
      p(
        strong("Non-Significant Terms: "),
        if (nrow(not_significant) > 0) {
          paste(not_significant$term, collapse = ", ")
        } else {
          "None"
        }
      ),
      
      tags$ul(
        
        lapply(seq_len(nrow(d)), function(i) {
          
          term <- d$term[i]
          estimate <- d$estimate[i]
          
          interpretation <- if (
            model$family$link == "identity"
          ) {
            
            paste0(
              "Estimated additive change in the response: ",
              signif(estimate, 4),
              " units."
            )
            
          } else {
            
            paste0(
              "Estimated percentage change in the expected response: ",
              round(100 * expm1(estimate), 4),
              "%."
            )
          }
          
          tags$li(
            strong(paste0(term, ": ")),
            interpretation,
            " Holding other predictors constant.",
            paste0(" ", d$significance[i], ".")
          )
        })
      ),
      
      p(
        "Numeric predictors represent a one-unit increase.",
        "Season coefficients represent comparisons with the reference season."
      ),
      
      helpText(
        "These are model-based associations, not causal effects.",
        "Inference may be affected by temporal dependence or overdispersion."
      )
    )
  })
  
  # ============================================================
  # GLM MODEL FIT
  # ============================================================
  
  # MODEL OBSERVATIONS
  glm_observations <- reactive({
    
    model <- glm_selected_model()
    models <- glm_models()
    
    d <- switch(
      glm_model_name(),
      temp_glm = glm_filtered_data(),
      precip_glm = models$d_wet,
      extreme_glm = models$annual_ext
    )
    
    # MATCH OBSERVATIONS TO MODEL ROWS
    index <- match(
      rownames(model.frame(model)),
      rownames(d)
    )
    
    validate(
      need(
        all(!is.na(index)),
        "Unable to match fitted model observations."
      )
    )
    
    d <- d[index, , drop = FALSE]
    
    d$period <- if (
      glm_model_name() == "extreme_glm"
    ) {
      as.character(d$year)
    } else {
      as.character(d$date)
    }
    
    d$time <- if (
      glm_model_name() == "extreme_glm"
    ) {
      as.Date(paste0(d$year, "-01-01"))
    } else {
      as.Date(d$date)
    }
    
    d$observed <- as.numeric(
      model.response(model.frame(model))
    )
    
    d$fitted <- as.numeric(fitted(model))
    
    d$residual <- as.numeric(
      residuals(model, type = "deviance")
    )
    
    d
  })
  
  # RESPONSE LABEL
  glm_response_label <- reactive({
    
    switch(
      glm_model_name(),
      temp_glm = "Temperature (°C)",
      precip_glm = "Precipitation (mm/day)",
      extreme_glm = "Annual Extreme Rainfall Days"
    )
  })
  
  # OBSERVED VS FITTED
  output$glm_fitted_plot <- renderPlotly({
    
    d <- glm_observations()
    
    p <- ggplot(
      d,
      aes(x = fitted, y = observed)
    ) +
      geom_point(
        colour = "#234E46",
        alpha = 0.4,
        size = 1.5
      ) +
      geom_abline(
        intercept = 0,
        slope = 1,
        colour = "#DA251D",
        linetype = "dashed"
      ) +
      labs(
        x = paste("Fitted", glm_response_label()),
        y = paste("Observed", glm_response_label())
      ) +
      theme_minimal()
    
    plotly::toWebGL(ggplotly(p))
  })
  
  # COEFFICIENT CONFIDENCE INTERVALS
  output$glm_coefficient_plot <- renderPlotly({
    
    d <- glm_coefficient_data()
    
    # EXCLUDE INTERCEPT
    d <- d[d$term != "(Intercept)", ]
    
    p <- ggplot(
      d,
      aes(
        x = term,
        y = estimate,
        colour = significance
      )
    ) +
      geom_hline(
        yintercept = 0,
        linetype = "dashed",
        colour = "grey50"
      ) +
      geom_errorbar(
        aes(ymin = lower, ymax = upper),
        width = 0.15
      ) +
      geom_point(size = 3) +
      coord_flip() +
      scale_colour_manual(
        values = c(
          "Significant" = "#234E46",
          "Not Significant" = "#E69F00"
        )
      ) +
      labs(
        title = paste0(
          (1 - glm_alpha()) * 100,
          "% Wald Confidence Intervals"
        ),
        x = NULL,
        y = "Coefficient Estimate",
        colour = "Significance"
      ) +
      theme_minimal()
    
    ggplotly(p)
  })
  
  # ============================================================
  # GLM DIAGNOSTICS
  # ============================================================
  
  # RESIDUALS VS FITTED
  output$glm_residual_plot <- renderPlotly({
    
    d <- glm_observations()
    
    p <- ggplot(
      d,
      aes(x = fitted, y = residual)
    ) +
      geom_point(
        colour = "#234E46",
        alpha = 0.4,
        size = 1.5
      ) +
      geom_hline(
        yintercept = 0,
        colour = "#DA251D",
        linetype = "dashed"
      ) +
      labs(
        x = "Fitted Values",
        y = "Deviance Residuals"
      ) +
      theme_minimal()
    
    plotly::toWebGL(ggplotly(p))
  })
  
  # RESIDUAL Q-Q PLOT
  output$glm_qq_plot <- renderPlotly({
    
    r <- glm_observations()$residual
    r <- r[is.finite(r)]
    
    qq <- qqnorm(r, plot.it = FALSE)
    
    d <- data.frame(
      theoretical = qq$x,
      sample = qq$y
    )
    
    # Q-Q REFERENCE LINE
    q <- quantile(r, c(0.25, 0.75))
    theoretical_q <- qnorm(c(0.25, 0.75))
    
    slope <- diff(q) / diff(theoretical_q)
    intercept <- q[1] - slope * theoretical_q[1]
    
    p <- ggplot(
      d,
      aes(x = theoretical, y = sample)
    ) +
      geom_point(
        colour = "#234E46",
        alpha = 0.5,
        size = 1.5
      ) +
      geom_abline(
        slope = slope,
        intercept = intercept,
        colour = "#DA251D",
        linetype = "dashed"
      ) +
      labs(
        x = "Theoretical Normal Quantiles",
        y = "Deviance Residual Quantiles"
      ) +
      theme_minimal()
    
    plotly::toWebGL(ggplotly(p))
  })
  
  # RESIDUALS OVER TIME
  output$glm_time_plot <- renderPlotly({
    
    d <- glm_observations()
    
    p <- ggplot(
      d,
      aes(x = time, y = residual)
    ) +
      geom_point(
        colour = "#234E46",
        alpha = 0.5,
        size = 1.2
      ) +
      geom_hline(
        yintercept = 0,
        colour = "#DA251D",
        linetype = "dashed"
      ) +
      labs(
        x = "Time",
        y = "Deviance Residuals"
      ) +
      theme_minimal()
    
    plotly::toWebGL(ggplotly(p))
  })
  
  # RESIDUAL DISTRIBUTION
  output$glm_residual_histogram <- renderPlotly({
    
    d <- glm_observations()
    
    p <- ggplot(d, aes(x = residual)) +
      geom_histogram(
        bins = 40,
        fill = "#52734D",
        colour = "white"
      ) +
      geom_vline(
        xintercept = 0,
        colour = "#DA251D",
        linetype = "dashed"
      ) +
      labs(
        x = "Deviance Residuals",
        y = "Frequency"
      ) +
      theme_minimal()
    
    ggplotly(p)
  })
  
  # DISPERSION STATISTICS
  glm_dispersion_data <- reactive({
    
    model <- glm_selected_model()
    
    pearson <- sum(
      residuals(model, type = "pearson")^2
    )
    
    df <- model$df.residual
    
    list(
      pearson = pearson,
      df = df,
      ratio = pearson / df
    )
  })
  
  # DISPERSION TABLE
  output$glm_dispersion <- renderTable({
    
    d <- glm_dispersion_data()
    
    data.frame(
      Statistic = c(
        "Pearson Chi-Square",
        "Residual Degrees of Freedom",
        "Estimated Dispersion"
      ),
      Value = round(
        c(d$pearson, d$df, d$ratio),
        4
      )
    )
    
  }, striped = TRUE)
  
  # DISPERSION INTERPRETATION
  output$glm_dispersion_conclusion <- renderText({
    
    model <- glm_selected_model()
    d <- glm_dispersion_data()
    
    if (model$family$family == "poisson") {
      
      if (d$ratio > 1.5) {
        
        paste(
          "Possible overdispersion detected.",
          "Poisson standard errors may be underestimated.",
          "Consider a quasi-Poisson or negative binomial model."
        )
        
      } else if (d$ratio < 0.5) {
        
        paste(
          "Possible underdispersion detected.",
          "The observed variation is lower than expected."
        )
        
      } else {
        
        paste(
          "The dispersion ratio is reasonably close to one.",
          "No substantial dispersion problem is indicated",
          "by this heuristic."
        )
      }
      
    } else {
      
      paste(
        "The dispersion parameter is estimated from the data.",
        "Unlike the Poisson model, it is not required",
        "to equal one."
      )
    }
  })
  
  # ============================================================
  # COOK'S DISTANCE
  # ============================================================
  
  # INFLUENCE ANALYSIS
  glm_cooks_analysis <- reactive({
    
    req(input$glm_cooks_multiplier)
    
    model <- glm_selected_model()
    d <- glm_observations()
    
    result <- detect_cooks_outliers(
      model,
      mult = input$glm_cooks_multiplier
    )
    
    d$cooks_distance <- as.numeric(result$cooks_d)
    
    d$is_influential <- (
      is.finite(d$cooks_distance) &
        d$cooks_distance > result$cutoff
    )
    
    d$status <- factor(
      ifelse(
        d$is_influential,
        "Influential",
        "Not Flagged"
      ),
      levels = c("Not Flagged", "Influential")
    )
    
    list(
      data = d,
      cutoff = result$cutoff,
      count = sum(d$is_influential)
    )
  })
  
  # INFLUENTIAL OBSERVATION COUNT
  output$glm_cooks_count <- renderText({
    format(
      glm_cooks_analysis()$count,
      big.mark = ","
    )
  })
  
  # COOK'S DISTANCE CUTOFF
  output$glm_cooks_cutoff <- renderText({
    signif(glm_cooks_analysis()$cutoff, 5)
  })
  
  # INFLUENTIAL PERCENTAGE
  output$glm_cooks_percentage <- renderText({
    
    result <- glm_cooks_analysis()
    
    paste0(
      round(
        100 * result$count / nrow(result$data),
        2
      ),
      "%"
    )
  })
  
  # COOK'S DISTANCE PLOT
  output$glm_cooks_plot <- renderPlotly({
    
    result <- glm_cooks_analysis()
    d <- result$data
    
    p <- ggplot(
      d,
      aes(
        x = time,
        y = cooks_distance,
        colour = status
      )
    ) +
      geom_point(
        alpha = 0.6,
        size = 1.5
      ) +
      geom_hline(
        yintercept = result$cutoff,
        colour = "#DA251D",
        linetype = "dashed"
      ) +
      scale_colour_manual(
        values = c(
          "Not Flagged" = "#234E46",
          "Influential" = "#DA251D"
        )
      ) +
      labs(
        x = "Time",
        y = "Cook's Distance",
        colour = "Status"
      ) +
      theme_minimal()
    
    plotly::toWebGL(ggplotly(p))
  })
  
  # INFLUENTIAL OBSERVATION TABLE
  output$glm_cooks_table <- DT::renderDT({
    
    d <- glm_cooks_analysis()$data
    
    d <- d[d$is_influential, ]
    
    d <- d[
      order(d$cooks_distance, decreasing = TRUE),
    ]
    
    result <- data.frame(
      Period = d$period,
      Observed = d$observed,
      Fitted = d$fitted,
      Residual = d$residual,
      "Cook's Distance" = d$cooks_distance,
      check.names = FALSE
    )
    
    DT::datatable(
      result,
      rownames = FALSE,
      filter = "top",
      options = list(
        pageLength = 10,
        scrollX = TRUE,
        order = list()
      )
    ) |>
      DT::formatRound(
        columns = c(
          "Observed",
          "Fitted",
          "Residual"
        ),
        digits = 4
      ) |>
      DT::formatSignif(
        columns = "Cook's Distance",
        digits = 5
      )
  })
  
  # NAVIGATE TO COOK'S DISTANCE ANALYSIS
  observeEvent(input$open_cooks, {
    
    bslib::nav_select(
      id = "main_navbar",
      selected = "Generalized Linear Model",
      session = session
    )
    
    bslib::nav_select(
      id = "glm_tabs",
      selected = "Influence Analysis",
      session = session
    )
  })
  
}