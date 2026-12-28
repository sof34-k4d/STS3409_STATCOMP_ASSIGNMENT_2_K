page_navbar(
  
  id = "main_navbar",
  title = "Climate Indicators in Hanoi, Vietnam",
  theme = bs_theme(brand = "brand.yml"),
  
  navbar_options = navbar_options(
    bg = "#DA251D",
    theme = "dark"
  ),
  
  # ASSUMPTIONS CHECKING
  nav_panel(
    "Assumptions Checking",
    
    layout_sidebar(
      
      sidebar = sidebar(
        
        card("Filter"),
        resizeable = TRUE,
        
        # CLIMATE VARIABLE
        radioButtons(
          "assumption_variable",
          "Climate Variable",
          choices = c(
            "Temperature" = "temperature",
            "Precipitation" = "precipitation",
            "Wind Speed" = "wind_speed"
          ),
          selected = "temperature"
        ),
        
        # GROUPING
        radioButtons(
          "assumption_grouping",
          "Grouping",
          choices = c(
            "Decade" = "decade",
            "Monsoon / Dry Season" = "season"
          ),
          selected = "decade"
        ),
        
        # SIGNIFICANCE LEVEL
        radioButtons(
          "assumption_alpha",
          "Significance Level",
          choices = c(
            "1%" = 0.01,
            "5%" = 0.05,
            "10%" = 0.10
          ),
          selected = 0.05,
          inline = TRUE
        ),
        
        # TIME WINDOW
        dateRangeInput(
          "assumption_date_range",
          "Time Window",
          start = min(climate_data$date),
          end = max(climate_data$date),
          min = min(climate_data$date),
          max = max(climate_data$date),
          format = "yyyy-mm-dd",
          separator = "to"
        )
      ),
      
      navset_card_tab(
        
        # NORMALITY
        nav_panel(
          "Normality",
          plotlyOutput("qq_plot"),
          tableOutput("shapiro_test")
        ),
        
        # INDEPENDENCE
        nav_panel(
          "Independence",
          plotlyOutput("acf_plot"),
          tableOutput("ljung_test")
        ),
        
        # HOMOGENEITY OF VARIANCE
        nav_panel(
          "Homogeneity of Variance",
          plotlyOutput("variance_plot"),
          tableOutput("levene_test")
        ),
        
        # INTERACTION PLOT
        nav_panel(
          "Interaction Plot",
          
          layout_columns(
            
            selectInput(
              "interaction_x",
              "X-axis Factor",
              choices = c(
                "Decade" = "decade",
                "Season" = "season_group"
              ),
              selected = "decade"
            ),
            
            selectInput(
              "interaction_trace",
              "Trace Factor",
              choices = c(
                "Decade" = "decade",
                "Season" = "season_group"
              ),
              selected = "season_group"
            ),
            
            col_widths = c(6, 6)
          ),
          
          plotlyOutput("interaction_plot")
        ),
        
        full_screen = TRUE
      )
    )
  ),
              

  # OUTLIER DETECTION
  nav_panel(
    "Outlier Detection",
    
    layout_sidebar(
      
      sidebar = sidebar(
        fillable = FALSE,
        
        card("Filter"),
        resizeable = TRUE,
        
        # DETECTION METHOD
        radioButtons(
          "outlier_method",
          "Detection Method",
          choices = c(
            "Z-score" = "zscore",
            "Interquartile Range (IQR)" = "iqr",
            "Mahalanobis Distance" = "mahalanobis"
          ),
          selected = "zscore"
        ),
        
        # MODEL-BASED OUTLIER DETECTION
        actionButton(
          "open_cooks",
          "Cook's Distance Analysis",
          icon = icon("chart-line"),
          width = "100%"
        ),
        
        # CLIMATE VARIABLE
        conditionalPanel(
          condition = "input.outlier_method != 'mahalanobis'",
          
          radioButtons(
            "outlier_variable",
            "Climate Variable",
            choices = c(
              "Temperature" = "temperature",
              "Precipitation" = "precipitation",
              "Wind Speed" = "wind_speed"
            )
          )
        ),
        
        # TIME WINDOW
        dateRangeInput(
          "outlier_date_range",
          "Time Window",
          start = min(climate_data$date),
          end = max(climate_data$date),
          min = min(climate_data$date),
          max = max(climate_data$date),
          format = "yyyy-mm-dd",
          separator = "to"
        ),
        
        # Z-SCORE THRESHOLD
        conditionalPanel(
          condition = "input.outlier_method == 'zscore'",
          
          sliderInput(
            "outlier_z_threshold",
            "Z-score Threshold",
            min = 1,
            max = 5,
            value = 3,
            step = 0.5
          )
        ),
        
        # IQR MULTIPLIER
        conditionalPanel(
          condition = "input.outlier_method == 'iqr'",
          
          sliderInput(
            "outlier_iqr_multiplier",
            "IQR Multiplier",
            min = 0.5,
            max = 3,
            value = 1.5,
            step = 0.25
          )
        ),
        
        # MAHALANOBIS CONFIDENCE LEVEL
        conditionalPanel(
          condition = "input.outlier_method == 'mahalanobis'",
          
          radioButtons(
            "outlier_mahal_alpha",
            "Confidence Level",
            choices = c(
              "99%" = 0.01,
              "95%" = 0.05,
              "90%" = 0.10
            ),
            selected = 0.01,
            inline = TRUE
          ),
          
          helpText(
            "Uses temperature, precipitation and wind speed."
          )
        )
      ),
      
      navset_card_tab(
        
        # DETECTION RESULTS
        nav_panel(
          "Detection Results",
          
          layout_columns(
            
            value_box(
              title = "Total Observations",
              value = textOutput("outlier_total")
            ),
            
            value_box(
              title = "Detected Outliers",
              value = textOutput("outlier_count")
            ),
            
            value_box(
              title = "Outlier Percentage",
              value = textOutput("outlier_percentage")
            ),
            
            col_widths = c(4, 4, 4)
          ),
          
          card(
            card_header("Detection Threshold"),
            tableOutput("outlier_threshold")
          ),
          
          card(
            full_screen = TRUE,
            card_header("Outlier Detection Plot"),
            plotlyOutput(
              "outlier_detection_plot",
              height = "500px"
            )
          )
        ),
        
        # GRAPHICAL ANALYSIS
        nav_panel(
          "Graphical Analysis",
          
          layout_columns(
            
            # INTERACTIVE BOXPLOT
            card(
              full_screen = TRUE,
              card_header("Interactive Boxplot"),
              
              plotlyOutput(
                "outlier_boxplot",
                height = "450px"
              )
            ),
            
            # INTERACTIVE SCATTERPLOT
            card(
              full_screen = TRUE,
              card_header("Interactive Scatterplot"),
              
              layout_columns(
                
                selectInput(
                  "outlier_scatter_x",
                  "X-axis Variable",
                  choices = c(
                    "Temperature" = "temperature",
                    "Precipitation" = "precipitation",
                    "Wind Speed" = "wind_speed"
                  ),
                  selected = "temperature"
                ),
                
                selectInput(
                  "outlier_scatter_y",
                  "Y-axis Variable",
                  choices = c(
                    "Temperature" = "temperature",
                    "Precipitation" = "precipitation",
                    "Wind Speed" = "wind_speed"
                  ),
                  selected = "precipitation"
                ),
                
                col_widths = c(6, 6)
              ),
              
              helpText(
                "Use Box Select or Lasso Select to inspect observations."
              ),
              
              plotlyOutput(
                "outlier_scatterplot",
                height = "350px"
              )
            ),
            
            col_widths = c(4, 8)
          ),
          
          # SELECTED OBSERVATIONS
          card(
            card_header("Selected Observations"),
            textOutput("outlier_selected_count"),
            DT::DTOutput("outlier_selected_table")
          )
        ),
        
        # DETECTED OUTLIERS
        nav_panel(
          "Detected Outliers",
          
          card(
            full_screen = TRUE,
            card_header("Detected Outlier Records"),
            DT::DTOutput("outlier_records")
          )
        ),
        
        full_screen = TRUE
      )
    )
  ),
  
  
  # ANOVA ENGINE
  nav_panel(
    "ANOVA Engine",
    
    layout_sidebar(
      
      sidebar = sidebar(
        
        card("Analysis Settings"),
        resizeable = TRUE,
        
        # ACTIVE FILTERS
        tableOutput("anova_filters"),
        
        # ANOVA METHOD
        conditionalPanel(
          condition = "input.assumption_grouping == 'decade'",
          
          radioButtons(
            "anova_method",
            "ANOVA Method",
            choices = c(
              "Classical ANOVA" = "classic",
              "Welch's ANOVA" = "welch"
            ),
            selected = "classic"
          )
        )
      ),
      
      navset_card_tab(
        
        # TEST RESULTS
        nav_panel(
          "Test Results",
          
          card(
            card_header("Hypotheses"),
            uiOutput("anova_hypotheses")
          ),
          
          layout_columns(
            
            value_box(
              title = "Test Statistic",
              value = textOutput("anova_statistic")
            ),
            
            value_box(
              title = "P-value",
              value = textOutput("anova_pvalue")
            ),
            
            value_box(
              title = "Decision",
              value = textOutput("anova_decision")
            ),
            
            col_widths = c(4, 4, 4)
          ),
          
          card(
            card_header("Statistical Test Results"),
            tableOutput("anova_results")
          ),
          
          card(
            card_header("Conclusion"),
            textOutput("anova_conclusion")
          )
        ),
        
        # DESCRIPTIVE STATISTICS
        nav_panel(
          "Descriptive Statistics",
          
          card(
            card_header("Group Summary"),
            tableOutput("anova_summary")
          ),
          
          card(
            full_screen = TRUE,
            card_header("Comparison of Group Means"),
            plotlyOutput("anova_means_plot")
          )
        ),
        
        # POST-HOC ANALYSIS
        nav_panel(
          "Post-Hoc Analysis",
          
          card(
            card_header("Pairwise Comparisons"),
            textOutput("anova_posthoc_method"),
            tableOutput("anova_posthoc")
          )
        ),
        
        full_screen = TRUE
      )
    )
  ),
  # GENERALIZED LINEAR MODEL
  nav_panel(
    "Generalized Linear Model",
    
    layout_sidebar(
      
      sidebar = sidebar(
        
        card("Filter"),
        resizable = TRUE,
        
        # MODEL SELECTION
        radioButtons(
          "glm_model",
          "Model Selection",
          choices = c(
            "Temperature" = "temp_glm",
            "Precipitation" = "precip_glm",
            "Extreme Rainfall" = "extreme_glm"
          ),
          selected = "temp_glm"
        ),
        
        # SIGNIFICANCE LEVEL
        radioButtons(
          "glm_alpha",
          "Significance Level",
          choices = c(
            "1%" = 0.01,
            "5%" = 0.05,
            "10%" = 0.10
          ),
          selected = 0.05,
          inline = TRUE
        ),
        
        # TIME WINDOW
        dateRangeInput(
          "glm_date_range",
          "Time Window",
          start = min(climate_data$date),
          end = max(climate_data$date),
          min = min(climate_data$date),
          max = max(climate_data$date),
          format = "yyyy-mm-dd",
          separator = "to"
        ),
        
        # MODEL INFORMATION
        card(
          card_header("Model Information"),
          tableOutput("glm_information")
        )
      ),
      
      navset_card_tab(
        
        id = "glm_tabs",
        # MODEL SUMMARY
        nav_panel(
          "Model Summary",
          
          layout_columns(
            
            value_box(
              title = "AIC",
              value = textOutput("glm_aic")
            ),
            
            value_box(
              title = "Residual Deviance",
              value = textOutput("glm_deviance")
            ),
            
            value_box(
              title = "Observations",
              value = textOutput("glm_nobs")
            ),
            
            col_widths = c(4, 4, 4)
          ),
          
          card(
            full_screen = TRUE,
            card_header("Regression Coefficients"),
            tableOutput("glm_coefficients")
          ),
          
          card(
            card_header("Statistical Interpretation"),
            uiOutput("glm_interpretation")
          )
        ),
        
        # MODEL FIT
        nav_panel(
          "Model Fit",
          
          layout_columns(
            
            card(
              full_screen = TRUE,
              card_header("Observed vs Fitted Values"),
              plotlyOutput("glm_fitted_plot")
            ),
            
            card(
              full_screen = TRUE,
              card_header("Coefficient Confidence Intervals"),
              plotlyOutput("glm_coefficient_plot")
            ),
            
            col_widths = c(6, 6)
          )
        ),
        
        # MODEL DIAGNOSTICS
        nav_panel(
          "Diagnostics",
          
          layout_columns(
            
            card(
              full_screen = TRUE,
              card_header("Residuals vs Fitted"),
              plotlyOutput("glm_residual_plot")
            ),
            
            card(
              full_screen = TRUE,
              card_header("Residual Q-Q Plot"),
              plotlyOutput("glm_qq_plot")
            ),
            
            card(
              full_screen = TRUE,
              card_header("Residuals Over Time"),
              plotlyOutput("glm_time_plot")
            ),
            
            card(
              full_screen = TRUE,
              card_header("Residual Distribution"),
              plotlyOutput("glm_residual_histogram")
            ),
            
            col_widths = c(6, 6, 6, 6)
          ),
          
          card(
            card_header("Dispersion Assessment"),
            tableOutput("glm_dispersion"),
            textOutput("glm_dispersion_conclusion")
          )
        ),
        
        # INFLUENCE ANALYSIS
        nav_panel(
          "Influence Analysis",
          
          layout_columns(
            
            value_box(
              title = "Influential Observations",
              value = textOutput("glm_cooks_count")
            ),
            
            value_box(
              title = "Cook's Distance Cutoff",
              value = textOutput("glm_cooks_cutoff")
            ),
            
            value_box(
              title = "Influential Percentage",
              value = textOutput("glm_cooks_percentage")
            ),
            
            col_widths = c(4, 4, 4)
          ),
          
          layout_columns(
            
            card(
              full_screen = TRUE,
              card_header("Cook's Distance"),
              
              sliderInput(
                "glm_cooks_multiplier",
                "Threshold Multiplier",
                min = 1,
                max = 10,
                value = 4,
                step = 1
              ),
              
              plotlyOutput("glm_cooks_plot")
            ),
            
            card(
              full_screen = TRUE,
              card_header("Influential Observations"),
              DT::DTOutput("glm_cooks_table")
            ),
            
            col_widths = c(7, 5)
          )
        ),
        
        full_screen = TRUE
      )
    )
  ))