# REFACTORED FREQUENCY ANALYSIS - MODULAR APPROACH
# ===============================================
# This is a refactored version with functions for better maintainability

library("lmomco")
library("RPostgres")
library(plyr)
library(tidyr)
library(stringr)
library(broom)
library(trend)      
library(changepoint) 
library(tseries)    
library(randtests)  
library(goftest)    
library(nortest)    

# Placeholder function - assumes database tables already exist
create_analysis_tables <- function(con) {
  # Tables assumed to already exist
  # If you need table creation, implement the actual CREATE TABLE statements here
  return(invisible(TRUE))
}

# ============================================================================
# DATA RETRIEVAL FUNCTIONS
# ============================================================================

get_station_data <- function(con, station_number, station_id) {
  # Use provided station_id (already retrieved from main query)
  station_id <- as.integer(station_id)
  log_message(paste("  Using station_id:", station_id, "for station:", station_number))
  log_message(paste("  Station_id type:", typeof(station_id)))
  
  # Retrieve instantaneous peak data
  inst_query <- sprintf("
    SELECT year, peak 
    FROM annual_instant_peaks 
    WHERE station_id = %d
    AND data_type = 'Q' AND peak_code = 'H'
    AND peak IS NOT NULL
    ORDER BY year
  ", station_id)
  
  # Retrieve daily maximum data  
  daily_query <- sprintf("
    SELECT year, max as peak
    FROM annual_statistics
    WHERE station_id = %d
    AND data_type = 'Q'
    AND max IS NOT NULL
    ORDER BY year
  ", station_id)
  
  # Execute queries with error handling
  tryCatch({
    inst_data <- dbGetQuery(con, inst_query)
    daily_data <- dbGetQuery(con, daily_query)
    
    # Ensure data frames have consistent structure
    if (nrow(inst_data) == 0) {
      inst_data <- data.frame(year = integer(0), peak = numeric(0))
    }
    if (nrow(daily_data) == 0) {
      daily_data <- data.frame(year = integer(0), peak = numeric(0))
    }
    
    # Remove any rows with NA values
    inst_data <- inst_data[!is.na(inst_data$peak) & !is.na(inst_data$year), ]
    daily_data <- daily_data[!is.na(daily_data$peak) & !is.na(daily_data$year), ]
    
    return(list(
      instantaneous = inst_data,
      daily = daily_data,
      station_id = station_id
    ))
  }, error = function(e) {
    stop(paste("Error retrieving data for station", station_number, ":", e$message))
  })
}

validate_data_sufficiency <- function(inst_data, daily_data) {
  # Count valid years and pairs for regression
  daily_valid_years <- nrow(daily_data)
  inst_valid_years <- nrow(inst_data)
  
  # Find overlapping years for regression
  common_years <- intersect(daily_data$year, inst_data$year)
  regression_pairs <- length(common_years)
  
  # Determine analysis capabilities
  can_do_daily_ffa <- daily_valid_years >= 10
  can_do_inst_ffa <- inst_valid_years >= 10
  can_do_regression <- regression_pairs >= 5
  can_fill_inst_gaps <- can_do_regression && daily_valid_years > inst_valid_years
  
  analysis_plan <- list(
    daily_years = daily_valid_years,
    inst_years = inst_valid_years,
    regression_pairs = regression_pairs,
    do_daily_ffa = can_do_daily_ffa,
    do_inst_ffa = can_do_inst_ffa,
    do_regression = can_do_regression,
    fill_inst_data = can_fill_inst_gaps,
    daily_only = can_do_daily_ffa && !can_do_inst_ffa,
    inst_only = can_do_inst_ffa && !can_do_daily_ffa,
    both_datasets = can_do_daily_ffa && can_do_inst_ffa,
    sufficient_for_analysis = can_do_daily_ffa || can_do_inst_ffa
  )
  
  return(analysis_plan)
}

# ============================================================================
# REGRESSION AND GAP FILLING FUNCTIONS
# ============================================================================

perform_regression_analysis <- function(inst_data, daily_data, analysis_plan) {
  if (!analysis_plan$do_regression) {
    # Handle daily-only stations where inst_data may be empty
    if (nrow(inst_data) == 0) {
      # For daily-only stations, create filled_peaks_data with daily values but NA instantaneous
      filled_peaks_data <- data.frame(
        year = daily_data$year,
        instantaneous_peak = rep(NA, nrow(daily_data)),
        daily_peak = daily_data$peak,
        is_filled = rep(FALSE, nrow(daily_data)),  # Not filled since no inst data exists
        stringsAsFactors = FALSE
      )
      
      # Return empty inst_data structure (no instantaneous analysis possible)
      empty_inst_data <- data.frame(
        year = integer(0),
        peak = numeric(0),
        filled = logical(0),
        stringsAsFactors = FALSE
      )
      
      return(list(
        regression_performed = FALSE,
        filled_data = empty_inst_data,
        filled_peaks_data = filled_peaks_data,
        regression_stats = NULL
      ))
    } else {
      # Normal case with instantaneous data present
      filled_peaks_data <- data.frame(
        year = inst_data$year,
        instantaneous_peak = inst_data$peak,
        daily_peak = daily_data$peak[match(inst_data$year, daily_data$year)],
        is_filled = FALSE,  # None were filled since no regression performed
        stringsAsFactors = FALSE
      )
      
      return(list(
        regression_performed = FALSE,
        filled_data = inst_data,
        filled_peaks_data = filled_peaks_data,
        regression_stats = NULL
      ))
    }
  }
  
  log_message(paste("  Regression: Daily data has", nrow(daily_data), "records"))
  log_message(paste("  Regression: Instantaneous data has", nrow(inst_data), "records"))
  
  # Create merged dataset like original script
  # Start with all daily years as base
  all_years <- sort(unique(daily_data$year))
  
  # Create merged data frame
  merged_data <- data.frame(
    year = all_years,
    daily_peak = daily_data$peak[match(all_years, daily_data$year)],
    stringsAsFactors = FALSE
  )
  
  # Add instantaneous data (will be NA for missing years)
  merged_data$inst_peak <- inst_data$peak[match(all_years, inst_data$year)]
  
  log_message(paste("  Regression: Merged data has", nrow(merged_data), "total years"))
  log_message(paste("  Regression: Missing inst data:", sum(is.na(merged_data$inst_peak)), "years"))
  
  # Find data for regression (both daily and inst available)
  regression_data <- merged_data[!is.na(merged_data$inst_peak), ]
  log_message(paste("  Regression: Using", nrow(regression_data), "pairs for regression"))
  
  # Perform linear regression
  lm_result <- lm(inst_peak ~ daily_peak, data = regression_data)
  
  # Get regression coefficients
  slope <- coef(lm_result)[2]
  intercept <- coef(lm_result)[1]
  
  log_message(paste("  Regression: Equation: Inst =", round(slope, 4), "* Daily +", round(intercept, 4)))
  
  # Fill missing instantaneous data using original approach
  filled_data <- merged_data
  missing_rows <- is.na(filled_data$inst_peak)
  
  log_message(paste("  Regression: Filling", sum(missing_rows), "missing values"))
  
  # Apply regression equation to missing values
  filled_data$inst_peak[missing_rows] <- slope * filled_data$daily_peak[missing_rows] + intercept
  filled_data$filled <- missing_rows
  
  # Create output in expected format for both analysis and database saving
  result_data <- data.frame(
    year = filled_data$year,
    peak = filled_data$inst_peak,
    filled = filled_data$filled,
    stringsAsFactors = FALSE
  )
  
  # Create database-ready format for filled peaks saving
  filled_peaks_data <- data.frame(
    year = filled_data$year,
    instantaneous_peak = filled_data$inst_peak,
    daily_peak = filled_data$daily_peak,
    is_filled = filled_data$filled,
    stringsAsFactors = FALSE
  )
  
  regression_stats <- list(
    slope = slope,
    intercept = intercept,
    r_squared = summary(lm_result)$r.squared,
    p_value = anova(lm_result)$"Pr(>F)"[1],
    pairs_used = nrow(regression_data),
    records_filled = sum(result_data$filled)
  )
  
  log_message(paste("  Regression: Final result has", nrow(result_data), "records"))
  log_message(paste("  Regression: Filled", sum(result_data$filled), "records"))
  
  return(list(
    regression_performed = TRUE,
    filled_data = result_data,
    filled_peaks_data = filled_peaks_data,
    regression_stats = regression_stats
  ))
}

# ============================================================================
# STATIONARITY AND TREND ANALYSIS FUNCTIONS
# ============================================================================

StationarityHomogeneityAnalysis = function(inst_peaks_clean, daily_peaks_clean, inst_years_clean, daily_years_clean, station) {
  # Initialize results storage
  stationarity_issues = 0
  test_results = list()
  
  # Initialize detrended data as copies of original
  inst_peaks_detrended = inst_peaks_clean
  daily_peaks_detrended = daily_peaks_clean
  
  log_message(paste("=== STATIONARITY ANALYSIS FOR STATION:", station, "==="))
  log_message(paste("  Instantaneous peaks data length:", length(inst_peaks_clean)))
  log_message(paste("  Daily peaks data length:", length(daily_peaks_clean)))
  log_message(paste("  Sample inst peaks (first 5):", paste(head(inst_peaks_clean, 5), collapse = ", ")))
  log_message(paste("  Sample daily peaks (first 5):", paste(head(daily_peaks_clean, 5), collapse = ", ")))
  
  ## INSTANTANEOUS PEAK ANALYSIS ##
  if (length(inst_peaks_clean) >= 10) {
    log_message(paste("  Running Mann-Kendall test for instantaneous peaks (n =", length(inst_peaks_clean), ")"))
    # Mann-Kendall trend test for instantaneous peaks
    mk_test_inst = tryCatch({
      mk.test(inst_peaks_clean)
    }, error = function(e) {
      log_message(paste("  ERROR in Mann-Kendall test (inst):", e$message))
      return(NULL)
    })
    
    if (!is.null(mk_test_inst)) {
      log_message(paste("  Mann-Kendall p-value (inst):", mk_test_inst$p.value))
      log_message(paste("  Mann-Kendall tau (inst):", mk_test_inst$statistic))
    }
    
    # Sen's slope estimator
    log_message(paste("  Running Sen's slope test for instantaneous peaks..."))
    sens_slope_inst = tryCatch({
      sens.slope(inst_peaks_clean)
    }, error = function(e) {
      log_message(paste("  ERROR in Sen's slope test (inst):", e$message))
      return(list(estimates = 0))
    })
    test_results$sens_slope_inst = sens_slope_inst$estimates
    log_message(paste("  Sen's slope (inst):", test_results$sens_slope_inst, "units/year"))
    
    # Check for significant trend and detrend if necessary
    if (!is.null(mk_test_inst) && !is.na(mk_test_inst$p.value) && mk_test_inst$p.value < 0.05) {
      log_message("SIGNIFICANT INSTANTANEOUS TREND DETECTED - Applying detrending")
      
      # Detrend using Sen's slope
      time_indices = 1:length(inst_peaks_clean)
      trend_values = sens_slope_inst$estimates * (time_indices - 1)
      inst_peaks_detrended = inst_peaks_clean - trend_values
      
      test_results$detrended_inst = TRUE
      test_results$trend_removed_inst = sens_slope_inst$estimates
      stationarity_issues = stationarity_issues + 1
    } else {
      test_results$detrended_inst = FALSE
      test_results$trend_removed_inst = 0
    }
    
    test_results$mk_pvalue_inst = if(!is.null(mk_test_inst)) mk_test_inst$p.value else NA
    test_results$mk_tau_inst = if(!is.null(mk_test_inst)) mk_test_inst$statistic else NA
    
    # Additional stationarity tests for instantaneous peaks
    log_message(paste("  Running additional stationarity tests for instantaneous peaks..."))
    
    # Pettitt test for change point detection
    pettitt_test_inst = tryCatch({
      library(trend)
      pettitt.test(inst_peaks_clean)
    }, error = function(e) {
      log_message(paste("  ERROR in Pettitt test (inst):", e$message))
      return(NULL)
    })
    
    if (!is.null(pettitt_test_inst)) {
      test_results$pettitt_pvalue_inst = pettitt_test_inst$p.value
      test_results$pettitt_change_year_inst = pettitt_test_inst$estimate
      log_message(paste("  Pettitt p-value (inst):", pettitt_test_inst$p.value))
      log_message(paste("  Pettitt change year (inst):", pettitt_test_inst$estimate))
    } else {
      test_results$pettitt_pvalue_inst = NA
      test_results$pettitt_change_year_inst = NA
    }
    
    # Split data for homogeneity tests (first half vs second half)
    if (length(inst_peaks_clean) >= 20) {
      midpoint = floor(length(inst_peaks_clean) / 2)
      first_half = inst_peaks_clean[1:midpoint]
      second_half = inst_peaks_clean[(midpoint + 1):length(inst_peaks_clean)]
      
      # Wilcoxon rank-sum test
      wilcox_test_inst = tryCatch({
        wilcox.test(first_half, second_half)
      }, error = function(e) {
        log_message(paste("  ERROR in Wilcoxon test (inst):", e$message))
        return(NULL)
      })
      
      if (!is.null(wilcox_test_inst)) {
        test_results$wilcox_pvalue_inst = wilcox_test_inst$p.value
        log_message(paste("  Wilcoxon p-value (inst):", wilcox_test_inst$p.value))
      } else {
        test_results$wilcox_pvalue_inst = NA
      }
      
      # Kolmogorov-Smirnov test
      ks_test_inst = tryCatch({
        ks.test(first_half, second_half)
      }, error = function(e) {
        log_message(paste("  ERROR in KS test (inst):", e$message))
        return(NULL)
      })
      
      if (!is.null(ks_test_inst)) {
        test_results$ks_pvalue_inst = ks_test_inst$p.value
        test_results$ks_statistic_inst = ks_test_inst$statistic
        log_message(paste("  KS p-value (inst):", ks_test_inst$p.value))
        log_message(paste("  KS statistic (inst):", ks_test_inst$statistic))
      } else {
        test_results$ks_pvalue_inst = NA
        test_results$ks_statistic_inst = NA
      }
      
      # F-test for variance homogeneity
      f_test_inst = tryCatch({
        var.test(first_half, second_half)
      }, error = function(e) {
        log_message(paste("  ERROR in F-test (inst):", e$message))
        return(NULL)
      })
      
      if (!is.null(f_test_inst)) {
        test_results$f_test_pvalue_inst = f_test_inst$p.value
        log_message(paste("  F-test p-value (inst):", f_test_inst$p.value))
      } else {
        test_results$f_test_pvalue_inst = NA
      }
    } else {
      test_results$wilcox_pvalue_inst = NA
      test_results$ks_pvalue_inst = NA
      test_results$ks_statistic_inst = NA
      test_results$f_test_pvalue_inst = NA
    }
    
    # Lag-1 autocorrelation test
    if (length(inst_peaks_clean) >= 15) {
      lag1_test_inst = tryCatch({
        # Calculate lag-1 autocorrelation
        acf_result = acf(inst_peaks_clean, lag.max = 1, plot = FALSE)
        acf_result$acf[2]  # lag-1 correlation
      }, error = function(e) {
        log_message(paste("  ERROR in Lag-1 autocorrelation test (inst):", e$message))
        return(NA)
      })
      
      test_results$lag1_autocorr_inst = lag1_test_inst
      log_message(paste("  Lag-1 autocorrelation (inst):", lag1_test_inst))
    } else {
      test_results$lag1_autocorr_inst = NA
    }
    
    # Buishand R test for change point detection
    buishand_r_test_inst = tryCatch({
      # Implement Buishand R test
      n = length(inst_peaks_clean)
      mean_val = mean(inst_peaks_clean)
      cumsum_deviations = cumsum(inst_peaks_clean - mean_val)
      R_stat = (max(cumsum_deviations) - min(cumsum_deviations)) / sd(inst_peaks_clean)
      
      # Approximate p-value calculation (simplified)
      # For proper implementation, would need exact critical values
      z_score = (R_stat - sqrt(n) * 0.5) / (sqrt(n) * 0.25)
      p_value = 2 * (1 - pnorm(abs(z_score)))
      
      list(statistic = R_stat, p.value = p_value)
    }, error = function(e) {
      log_message(paste("  ERROR in Buishand R test (inst):", e$message))
      return(NULL)
    })
    
    if (!is.null(buishand_r_test_inst)) {
      test_results$buishand_r_statistic_inst = buishand_r_test_inst$statistic
      test_results$buishand_r_pvalue_inst = buishand_r_test_inst$p.value
      log_message(paste("  Buishand R statistic (inst):", buishand_r_test_inst$statistic))
      log_message(paste("  Buishand R p-value (inst):", buishand_r_test_inst$p.value))
    } else {
      test_results$buishand_r_statistic_inst = NA
      test_results$buishand_r_pvalue_inst = NA
    }
    
  } else {
    test_results$mk_pvalue_inst = NA
    test_results$mk_tau_inst = NA
    test_results$sens_slope_inst = NA
    test_results$detrended_inst = FALSE
    test_results$trend_removed_inst = 0
    test_results$pettitt_pvalue_inst = NA
    test_results$pettitt_change_year_inst = NA
    test_results$wilcox_pvalue_inst = NA
    test_results$ks_pvalue_inst = NA
    test_results$ks_statistic_inst = NA
    test_results$f_test_pvalue_inst = NA
    test_results$lag1_autocorr_inst = NA
    test_results$buishand_r_statistic_inst = NA
    test_results$buishand_r_pvalue_inst = NA
  }

  ## DAILY PEAK ANALYSIS ##
  if (length(daily_peaks_clean) >= 10) {
    log_message(paste("  Running Mann-Kendall test for daily peaks (n =", length(daily_peaks_clean), ")"))
    # Mann-Kendall trend test for daily peaks
    mk_test_daily = tryCatch({
      mk.test(daily_peaks_clean)
    }, error = function(e) {
      log_message(paste("  ERROR in Mann-Kendall test (daily):", e$message))
      return(NULL)
    })
    
    if (!is.null(mk_test_daily)) {
      log_message(paste("  Mann-Kendall p-value (daily):", mk_test_daily$p.value))
      log_message(paste("  Mann-Kendall tau (daily):", mk_test_daily$statistic))
    }
    
    # Sen's slope estimator
    log_message(paste("  Running Sen's slope test for daily peaks..."))
    sens_slope_daily = tryCatch({
      sens.slope(daily_peaks_clean)
    }, error = function(e) {
      log_message(paste("  ERROR in Sen's slope test (daily):", e$message))
      return(list(estimates = 0))
    })
    test_results$sens_slope_daily = sens_slope_daily$estimates
    log_message(paste("  Sen's slope (daily):", test_results$sens_slope_daily, "units/year"))
    
    # Check for significant trend and detrend if necessary
    if (!is.null(mk_test_daily) && !is.na(mk_test_daily$p.value) && mk_test_daily$p.value < 0.05) {
      log_message("SIGNIFICANT DAILY TREND DETECTED - Applying detrending")
      
      # Detrend using Sen's slope
      time_indices = 1:length(daily_peaks_clean)
      trend_values = sens_slope_daily$estimates * (time_indices - 1)
      daily_peaks_detrended = daily_peaks_clean - trend_values
      
      test_results$detrended_daily = TRUE
      test_results$trend_removed_daily = sens_slope_daily$estimates
      stationarity_issues = stationarity_issues + 1
    } else {
      test_results$detrended_daily = FALSE
      test_results$trend_removed_daily = 0
    }
    
    test_results$mk_pvalue_daily = if(!is.null(mk_test_daily)) mk_test_daily$p.value else NA
    test_results$mk_tau_daily = if(!is.null(mk_test_daily)) mk_test_daily$statistic else NA
    
    # Additional stationarity tests for daily peaks
    log_message(paste("  Running additional stationarity tests for daily peaks..."))
    
    # Pettitt test for change point detection
    pettitt_test_daily = tryCatch({
      pettitt.test(daily_peaks_clean)
    }, error = function(e) {
      log_message(paste("  ERROR in Pettitt test (daily):", e$message))
      return(NULL)
    })
    
    if (!is.null(pettitt_test_daily)) {
      test_results$pettitt_pvalue_daily = pettitt_test_daily$p.value
      test_results$pettitt_change_year_daily = pettitt_test_daily$estimate
      log_message(paste("  Pettitt p-value (daily):", pettitt_test_daily$p.value))
      log_message(paste("  Pettitt change year (daily):", pettitt_test_daily$estimate))
    } else {
      test_results$pettitt_pvalue_daily = NA
      test_results$pettitt_change_year_daily = NA
    }
    
    # Additional tests for daily peaks (similar to instantaneous)
    if (length(daily_peaks_clean) >= 20) {
      midpoint_daily = floor(length(daily_peaks_clean) / 2)
      first_half_daily = daily_peaks_clean[1:midpoint_daily]
      second_half_daily = daily_peaks_clean[(midpoint_daily + 1):length(daily_peaks_clean)]
      
      # Wilcoxon rank-sum test for daily peaks
      wilcox_test_daily = tryCatch({
        wilcox.test(first_half_daily, second_half_daily)
      }, error = function(e) {
        log_message(paste("  ERROR in Wilcoxon test (daily):", e$message))
        return(NULL)
      })
      
      if (!is.null(wilcox_test_daily)) {
        test_results$wilcox_pvalue_daily = wilcox_test_daily$p.value
        log_message(paste("  Wilcoxon p-value (daily):", wilcox_test_daily$p.value))
      } else {
        test_results$wilcox_pvalue_daily = NA
      }
      
      # Kolmogorov-Smirnov test for daily peaks
      ks_test_daily = tryCatch({
        ks.test(first_half_daily, second_half_daily)
      }, error = function(e) {
        log_message(paste("  ERROR in KS test (daily):", e$message))
        return(NULL)
      })
      
      if (!is.null(ks_test_daily)) {
        test_results$ks_pvalue_daily = ks_test_daily$p.value
        test_results$ks_statistic_daily = ks_test_daily$statistic
        log_message(paste("  KS p-value (daily):", ks_test_daily$p.value))
        log_message(paste("  KS statistic (daily):", ks_test_daily$statistic))
      } else {
        test_results$ks_pvalue_daily = NA
        test_results$ks_statistic_daily = NA
      }
      
      # F-test for variance homogeneity
      f_test_daily = tryCatch({
        var.test(first_half_daily, second_half_daily)
      }, error = function(e) {
        log_message(paste("  ERROR in F-test (daily):", e$message))
        return(NULL)
      })
      
      if (!is.null(f_test_daily)) {
        test_results$f_test_pvalue_daily = f_test_daily$p.value
        log_message(paste("  F-test p-value (daily):", f_test_daily$p.value))
      } else {
        test_results$f_test_pvalue_daily = NA
      }
    } else {
      test_results$wilcox_pvalue_daily = NA
      test_results$ks_pvalue_daily = NA
      test_results$ks_statistic_daily = NA
      test_results$f_test_pvalue_daily = NA
    }
    
    # Lag-1 autocorrelation test for daily peaks
    if (length(daily_peaks_clean) >= 15) {
      lag1_test_daily = tryCatch({
        acf_result = acf(daily_peaks_clean, lag.max = 1, plot = FALSE)
        acf_result$acf[2]
      }, error = function(e) {
        log_message(paste("  ERROR in Lag-1 autocorrelation test (daily):", e$message))
        return(NA)
      })
      
      test_results$lag1_autocorr_daily = lag1_test_daily
      log_message(paste("  Lag-1 autocorrelation (daily):", lag1_test_daily))
    } else {
      test_results$lag1_autocorr_daily = NA
    }
    
    # Buishand R test for daily peaks
    buishand_r_test_daily = tryCatch({
      n = length(daily_peaks_clean)
      mean_val = mean(daily_peaks_clean)
      cumsum_deviations = cumsum(daily_peaks_clean - mean_val)
      R_stat = (max(cumsum_deviations) - min(cumsum_deviations)) / sd(daily_peaks_clean)
      
      z_score = (R_stat - sqrt(n) * 0.5) / (sqrt(n) * 0.25)
      p_value = 2 * (1 - pnorm(abs(z_score)))
      
      list(statistic = R_stat, p.value = p_value)
    }, error = function(e) {
      log_message(paste("  ERROR in Buishand R test (daily):", e$message))
      return(NULL)
    })
    
    if (!is.null(buishand_r_test_daily)) {
      test_results$buishand_r_statistic_daily = buishand_r_test_daily$statistic
      test_results$buishand_r_pvalue_daily = buishand_r_test_daily$p.value
      log_message(paste("  Buishand R statistic (daily):", buishand_r_test_daily$statistic))
      log_message(paste("  Buishand R p-value (daily):", buishand_r_test_daily$p.value))
    } else {
      test_results$buishand_r_statistic_daily = NA
      test_results$buishand_r_pvalue_daily = NA
    }
    
  } else {
    test_results$mk_pvalue_daily = NA
    test_results$mk_tau_daily = NA
    test_results$sens_slope_daily = NA
    test_results$detrended_daily = FALSE
    test_results$trend_removed_daily = 0
    test_results$pettitt_pvalue_daily = NA
    test_results$pettitt_change_year_daily = NA
    test_results$wilcox_pvalue_daily = NA
    test_results$ks_pvalue_daily = NA
    test_results$ks_statistic_daily = NA
    test_results$f_test_pvalue_daily = NA
    test_results$lag1_autocorr_daily = NA
    test_results$buishand_r_statistic_daily = NA
    test_results$buishand_r_pvalue_daily = NA
  }

  # Store results
  test_results$stationarity_issues = stationarity_issues
  test_results$station = station
  test_results$overall_assessment = "Analysis completed"
  test_results$recommendation = "Review results"

  # Return results with trend slopes for detrending
  return(list(
    test_results = test_results,
    inst_peaks_detrended = inst_peaks_detrended,
    daily_peaks_detrended = daily_peaks_detrended,
    trend_slope_inst = if(length(inst_peaks_clean) >= 10) test_results$sens_slope_inst else 0,
    trend_slope_daily = if(length(daily_peaks_clean) >= 10) test_results$sens_slope_daily else 0
  ))
}

perform_stationarity_analysis <- function(inst_peaks, daily_peaks, station_number) {
  # Create year sequences for the data
  inst_years <- if(length(inst_peaks) > 0) 1:length(inst_peaks) else c()
  daily_years <- if(length(daily_peaks) > 0) 1:length(daily_peaks) else c()
  
  return(StationarityHomogeneityAnalysis(inst_peaks, daily_peaks, inst_years, daily_years, station_number))
}

apply_detrending <- function(data, trend_slope, data_type = "daily") {
  if (is.null(trend_slope) || is.na(trend_slope) || trend_slope == 0) {
    return(list(
      detrended_data = data,
      detrending_applied = FALSE,
      trend_removed = 0
    ))
  }
  
  years_sequence <- 1:length(data)
  trend_component <- trend_slope * years_sequence
  detrended_data <- data - trend_component
  
  print(paste("Detrending applied to", data_type, "data"))
  print(paste("Trend removed:", round(trend_slope, 4), "units/year"))
  print(paste("Original mean:", round(mean(data), 2)))
  print(paste("Detrended mean:", round(mean(detrended_data), 2)))
  
  return(list(
    detrended_data = detrended_data,
    detrending_applied = TRUE,
    trend_removed = trend_slope
  ))
}

# ============================================================================
# FREQUENCY ANALYSIS FUNCTIONS
# ============================================================================

calculate_lmoments <- function(data, data_type = "unknown") {
  if (length(data) < 10 || all(is.na(data))) {
    print(paste("Insufficient data for L-moments calculation:", data_type))
    return(NULL)
  }
  
  tryCatch({
    clean_data <- na.omit(data)
    if (length(clean_data) < 10) {
      print(paste("Insufficient clean data for L-moments:", data_type))
      return(NULL)
    }
    
    lmr <- lmom.ub(clean_data)
    if (is.null(lmr) || any(is.na(lmr))) {
      print(paste("L-moments calculation failed:", data_type))
      return(NULL)
    }
    
    print(paste("L-moments computed successfully for", data_type, "data"))
    return(lmr)
  }, error = function(e) {
    print(paste("Error calculating L-moments for", data_type, ":", e$message))
    return(NULL)
  })
}

perform_frequency_analysis <- function(data, lmr, prob, data_type = "unknown") {
  if (is.null(lmr) || length(data) < 10) {
    print(paste("Skipping frequency analysis for", data_type, "- insufficient data"))
    return(list(
      gev = rep(NA, length(prob)),
      lp3 = rep(NA, length(prob)),
      ln3 = rep(NA, length(prob)),
      wakeby = rep(NA, length(prob)),
      glo = rep(NA, length(prob)),
      weibull = rep(NA, length(prob)),
      gumbel = rep(NA, length(prob))
    ))
  }
  
  tryCatch({
    # For LP3, use log-transformed data like the working code
    log_data <- log10(data)
    log_lmr <- lmoms(log_data)  # Use lmoms() for log data like working code
    
    # Calculate LP3 in log space, then transform back
    lp3_log <- quape3(prob, parpe3(log_lmr))
    lp3_flows <- 10^lp3_log  # Transform back from log10
    
    results <- list(
      gev = round(quagev(prob, pargev(lmr)), 2),
      lp3 = round(lp3_flows, 2),  # Use transformed LP3 values
      ln3 = round(qualn3(prob, parln3(lmr)), 2),
      wakeby = round(quawak(prob, parwak(lmr)), 2),
      glo = round(quaglo(prob, parglo(lmr)), 2),
      weibull = round(quawei(prob, parwei(lmr)), 2),
      gumbel = round(quagum(prob, pargum(lmr)), 2)
    )
    
    print(paste("Frequency analysis completed for", data_type))
    return(results)
  }, error = function(e) {
    print(paste("Error in frequency analysis for", data_type, ":", e$message))
    return(list(
      gev = rep(NA, length(prob)),
      lp3 = rep(NA, length(prob)),
      ln3 = rep(NA, length(prob)),
      wakeby = rep(NA, length(prob)),
      glo = rep(NA, length(prob)),
      weibull = rep(NA, length(prob)),
      gumbel = rep(NA, length(prob))
    ))
  })
}

calculate_return_periods <- function(data, lmr, data_type = "unknown") {
  if (is.null(lmr) || length(data) < 10) {
    return(list(
      gev = rep(NA, length(data)),
      lp3 = rep(NA, length(data)),
      ln3 = rep(NA, length(data)),
      wakeby = rep(NA, length(data)),
      glo = rep(NA, length(data)),
      weibull = rep(NA, length(data)),
      gumbel = rep(NA, length(data))
    ))
  }
  
  tryCatch({
    clean_data <- na.omit(data)
    
    # Calculate CDFs
    prob_gev <- cdfgev(clean_data, pargev(lmr))
    prob_lp3 <- cdfpe3(clean_data, parpe3(lmr))
    prob_ln3 <- cdfln3(clean_data, parln3(lmr))
    prob_wak <- cdfwak(clean_data, parwak(lmr))
    prob_glo <- cdfglo(clean_data, parglo(lmr))
    prob_wei <- cdfwei(clean_data, parwei(lmr))
    prob_gum <- cdfgum(clean_data, pargum(lmr))
    
    # Convert to return periods
    return(list(
      gev = round(1 / (1 - prob_gev), 2),
      lp3 = round(1 / (1 - prob_lp3), 2),
      ln3 = round(1 / (1 - prob_ln3), 2),
      wakeby = round(1 / (1 - prob_wak), 2),
      glo = round(1 / (1 - prob_glo), 2),
      weibull = round(1 / (1 - prob_wei), 2),
      gumbel = round(1 / (1 - prob_gum), 2)
    ))
  }, error = function(e) {
    print(paste("Error calculating return periods for", data_type, ":", e$message))
    return(list(
      gev = rep(NA, length(data)),
      lp3 = rep(NA, length(data)),
      ln3 = rep(NA, length(data)),
      wakeby = rep(NA, length(data)),
      glo = rep(NA, length(data)),
      weibull = rep(NA, length(data)),
      gumbel = rep(NA, length(data))
    ))
  })
}

# ============================================================================
# DATABASE STORAGE FUNCTIONS
# ============================================================================

# Function to save regression analysis results to database
save_regression_analysis <- function(con, station_id, regression_stats) {
  tryCatch({
    log_message("  Saving regression analysis to database...")
    
    # Delete existing regression results for this station
    dbExecute(con, sprintf("DELETE FROM regression_analysis WHERE station_id = %d", station_id))
    
    # Extract values safely
    slope <- if(is.null(regression_stats$slope)) NA else regression_stats$slope
    intercept <- if(is.null(regression_stats$intercept)) NA else regression_stats$intercept
    r_squared <- if(is.null(regression_stats$r_squared)) NA else regression_stats$r_squared
    valid_pairs <- if(is.null(regression_stats$valid_pairs)) 0 else regression_stats$valid_pairs
    regression_successful <- if(is.null(regression_stats$successful)) FALSE else regression_stats$successful
    
    # Insert new regression results
    insert_query <- sprintf("
      INSERT INTO regression_analysis (station_id, slope, intercept, r_squared, valid_pairs, regression_successful)
      VALUES (%d, %s, %s, %s, %d, %s)
    ", station_id, 
       ifelse(is.na(slope), "NULL", slope),
       ifelse(is.na(intercept), "NULL", intercept),
       ifelse(is.na(r_squared), "NULL", r_squared),
       valid_pairs,
       ifelse(regression_successful, "TRUE", "FALSE"))
    
    dbExecute(con, insert_query)
    log_message("  Database: Regression analysis results saved successfully")
    return(TRUE)
    
  }, error = function(e) {
    log_message(paste("  ERROR saving regression analysis:", e$message))
    return(FALSE)
  })
}

# Function to save stationarity analysis results to database
save_stationarity_analysis <- function(con, station_id, stationarity_results) {
  tryCatch({
    log_message("  Saving stationarity analysis to database...")
    
    # Delete existing stationarity results for this station
    dbExecute(con, sprintf("DELETE FROM stationarity_analysis WHERE station_id = %d", station_id))
    
    # Safe value extraction with defaults
    get_safe_value <- function(val, default = NA) {
      if (is.null(val) || length(val) == 0 || all(is.na(val))) {
        return(default)
      }
      # Ensure single value return
      return(val[1])
    }
    
    # Debug: Print stationarity_results structure
    log_message(paste("  Debug: stationarity_results structure:"))
    log_message(paste("    mk_tau_inst:", stationarity_results$test_results$mk_tau_inst))
    log_message(paste("    mk_pvalue_inst:", stationarity_results$test_results$mk_pvalue_inst))
    log_message(paste("    mk_tau_daily:", stationarity_results$test_results$mk_tau_daily))
    log_message(paste("    mk_pvalue_daily:", stationarity_results$test_results$mk_pvalue_daily))
    
    # Extract values safely from stationarity_results$test_results (correct nested structure)
    mk_tau_inst <- get_safe_value(stationarity_results$test_results$mk_tau_inst)
    mk_pvalue_inst <- get_safe_value(stationarity_results$test_results$mk_pvalue_inst)
    mk_tau_daily <- get_safe_value(stationarity_results$test_results$mk_tau_daily)
    mk_pvalue_daily <- get_safe_value(stationarity_results$test_results$mk_pvalue_daily)
    sens_slope_inst <- get_safe_value(stationarity_results$test_results$sens_slope_inst)
    sens_slope_daily <- get_safe_value(stationarity_results$test_results$sens_slope_daily)
    lag1_autocorr_inst <- get_safe_value(stationarity_results$test_results$lag1_autocorr_inst)
    lag1_autocorr_daily <- get_safe_value(stationarity_results$test_results$lag1_autocorr_daily)
    f_test_pvalue_inst <- get_safe_value(stationarity_results$test_results$f_test_pvalue_inst)
    f_test_pvalue_daily <- get_safe_value(stationarity_results$test_results$f_test_pvalue_daily)
    buishand_r_pvalue_inst <- get_safe_value(stationarity_results$test_results$buishand_r_pvalue_inst)
    buishand_r_pvalue_daily <- get_safe_value(stationarity_results$test_results$buishand_r_pvalue_daily)
    buishand_r_statistic_inst <- get_safe_value(stationarity_results$test_results$buishand_r_statistic_inst)
    buishand_r_statistic_daily <- get_safe_value(stationarity_results$test_results$buishand_r_statistic_daily)
    
    # Debug: Print extracted values
    log_message(paste("  Debug: extracted values:"))
    log_message(paste("    mk_tau_inst:", mk_tau_inst))
    log_message(paste("    mk_pvalue_inst:", mk_pvalue_inst))
    log_message(paste("    mk_tau_daily:", mk_tau_daily))
    log_message(paste("    mk_pvalue_daily:", mk_pvalue_daily))
    log_message(paste("    sens_slope_inst:", sens_slope_inst))
    log_message(paste("    sens_slope_daily:", sens_slope_daily))
    log_message(paste("    lag1_autocorr_inst:", lag1_autocorr_inst))
    log_message(paste("    lag1_autocorr_daily:", lag1_autocorr_daily))
    log_message(paste("    f_test_pvalue_inst:", f_test_pvalue_inst))
    log_message(paste("    f_test_pvalue_daily:", f_test_pvalue_daily))
    log_message(paste("    buishand_r_pvalue_inst:", buishand_r_pvalue_inst))
    log_message(paste("    buishand_r_pvalue_daily:", buishand_r_pvalue_daily))
    pettitt_pvalue_inst <- get_safe_value(stationarity_results$test_results$pettitt_pvalue_inst)
    pettitt_change_year_inst <- get_safe_value(stationarity_results$test_results$pettitt_change_year_inst)
    pettitt_pvalue_daily <- get_safe_value(stationarity_results$test_results$pettitt_pvalue_daily)
    pettitt_change_year_daily <- get_safe_value(stationarity_results$test_results$pettitt_change_year_daily)
    wilcox_pvalue_inst <- get_safe_value(stationarity_results$test_results$wilcox_pvalue_inst)
    wilcox_pvalue_daily <- get_safe_value(stationarity_results$test_results$wilcox_pvalue_daily)
    ks_pvalue_inst <- get_safe_value(stationarity_results$test_results$ks_pvalue_inst)
    ks_pvalue_daily <- get_safe_value(stationarity_results$test_results$ks_pvalue_daily)
    ks_statistic_inst <- get_safe_value(stationarity_results$test_results$ks_statistic_inst)
    ks_statistic_daily <- get_safe_value(stationarity_results$test_results$ks_statistic_daily)
    detrended_inst <- get_safe_value(stationarity_results$test_results$detrended_inst, FALSE)
    detrended_daily <- get_safe_value(stationarity_results$test_results$detrended_daily, FALSE)
    trend_removed_inst <- get_safe_value(stationarity_results$test_results$trend_removed_inst, 0)
    trend_removed_daily <- get_safe_value(stationarity_results$test_results$trend_removed_daily, 0)
    overall_assessment <- get_safe_value(stationarity_results$test_results$overall_assessment, "Analysis completed")
    recommendation <- get_safe_value(stationarity_results$test_results$recommendation, "Review results")
    
    # Insert stationarity analysis results
    insert_query <- sprintf("
      INSERT INTO stationarity_analysis (
        station_id, mk_tau_inst, mk_pvalue_inst, mk_tau_daily, mk_pvalue_daily,
        sens_slope_inst, sens_slope_daily,
        lag1_autocorr_inst, lag1_autocorr_daily, f_test_pvalue_inst, f_test_pvalue_daily,
        buishand_r_pvalue_inst, buishand_r_pvalue_daily, buishand_r_statistic_inst, buishand_r_statistic_daily,
        pettitt_pvalue_inst, pettitt_change_year_inst, pettitt_pvalue_daily, pettitt_change_year_daily,
        wilcox_pvalue_inst, wilcox_pvalue_daily, ks_pvalue_inst, ks_pvalue_daily, ks_statistic_inst, ks_statistic_daily,
        detrended_inst, detrended_daily, trend_removed_inst, trend_removed_daily,
        overall_assessment, recommendation
      ) VALUES (
        %d, %s, %s, %s, %s, %s, %s, %s, %s, %s, %s, %s, %s, %s, %s, %s, %s, %s, %s, %s, %s, %s, %s, %s, %s, %s, %s, %s, %s, '%s', '%s'
      )
    ", station_id,
       ifelse(is.na(mk_tau_inst), "NULL", mk_tau_inst),
       ifelse(is.na(mk_pvalue_inst), "NULL", mk_pvalue_inst),
       ifelse(is.na(mk_tau_daily), "NULL", mk_tau_daily),
       ifelse(is.na(mk_pvalue_daily), "NULL", mk_pvalue_daily),
       ifelse(is.na(sens_slope_inst), "NULL", sens_slope_inst),
       ifelse(is.na(sens_slope_daily), "NULL", sens_slope_daily),
       ifelse(is.na(lag1_autocorr_inst), "NULL", lag1_autocorr_inst),
       ifelse(is.na(lag1_autocorr_daily), "NULL", lag1_autocorr_daily),
       ifelse(is.na(f_test_pvalue_inst), "NULL", f_test_pvalue_inst),
       ifelse(is.na(f_test_pvalue_daily), "NULL", f_test_pvalue_daily),
       ifelse(is.na(buishand_r_pvalue_inst), "NULL", buishand_r_pvalue_inst),
       ifelse(is.na(buishand_r_pvalue_daily), "NULL", buishand_r_pvalue_daily),
       ifelse(is.na(buishand_r_statistic_inst), "NULL", buishand_r_statistic_inst),
       ifelse(is.na(buishand_r_statistic_daily), "NULL", buishand_r_statistic_daily),
       ifelse(is.na(pettitt_pvalue_inst), "NULL", pettitt_pvalue_inst),
       ifelse(is.na(pettitt_change_year_inst), "NULL", pettitt_change_year_inst),
       ifelse(is.na(pettitt_pvalue_daily), "NULL", pettitt_pvalue_daily),
       ifelse(is.na(pettitt_change_year_daily), "NULL", pettitt_change_year_daily),
       ifelse(is.na(wilcox_pvalue_inst), "NULL", wilcox_pvalue_inst),
       ifelse(is.na(wilcox_pvalue_daily), "NULL", wilcox_pvalue_daily),
       ifelse(is.na(ks_pvalue_inst), "NULL", ks_pvalue_inst),
       ifelse(is.na(ks_pvalue_daily), "NULL", ks_pvalue_daily),
       ifelse(is.na(ks_statistic_inst), "NULL", ks_statistic_inst),
       ifelse(is.na(ks_statistic_daily), "NULL", ks_statistic_daily),
       ifelse(detrended_inst, "TRUE", "FALSE"),
       ifelse(detrended_daily, "TRUE", "FALSE"),
       ifelse(is.na(trend_removed_inst), "NULL", trend_removed_inst),
       ifelse(is.na(trend_removed_daily), "NULL", trend_removed_daily),
       gsub("'", "''", as.character(overall_assessment)),  # Escape single quotes
       gsub("'", "''", as.character(recommendation)))      # Escape single quotes
    
    dbExecute(con, insert_query)
    log_message("  Database: Stationarity analysis results saved successfully")
    return(TRUE)
    
  }, error = function(e) {
    log_message(paste("  ERROR saving stationarity analysis:", e$message))
    return(FALSE)
  })
}

# Function to save frequency analysis results to database
save_frequency_analysis <- function(con, station_id, frequency_results) {
  tryCatch({
    log_message("  Saving frequency analysis to database...")
    
    # Delete existing frequency results for this station
    dbExecute(con, sprintf("DELETE FROM frequency_analysis WHERE station_id = %d", station_id))
    
    # Helper function to safely format values for SQL
    safe_sql_val <- function(val) {
      if (is.null(val) || is.na(val) || length(val) == 0 || val == "NULL") {
        return("NULL")
      }
      # For numeric values, return as-is (no quotes)
      return(as.character(val))
    }
    
    # Helper function to extract distribution parameters
    extract_params <- function(lmr, dist_name) {
      if (is.null(lmr)) return(list())
      
      tryCatch({
        if (dist_name == "gev") {
          params <- pargev(lmr)
          return(list(xi = params$para[1], alpha = params$para[2], kappa = params$para[3]))
        } else if (dist_name == "lp3") {
          params <- parpe3(lmr)
          return(list(mu = params$para[1], sigma = params$para[2], gamma = params$para[3]))
        } else if (dist_name == "ln3") {
          params <- parln3(lmr)
          return(list(zeta = params$para[1], mulog = params$para[2], sigmalog = params$para[3]))
        } else if (dist_name == "wakeby") {
          params <- parwak(lmr)
          return(list(xi = params$para[1], alpha = params$para[2], beta = params$para[3], 
                     gamma = params$para[4], delta = params$para[5]))
        } else if (dist_name == "glo") {
          params <- parglo(lmr)
          return(list(xi = params$para[1], alpha = params$para[2], kappa = params$para[3]))
        }
        return(list())
      }, error = function(e) {
        return(list())
      })
    }
    
    # Save results for each data type (instantaneous and daily)
    data_types <- names(frequency_results)
    
    for (data_type in data_types) {
      freq_data <- frequency_results[[data_type]]
      
      # Skip if no data for this type
      if (is.null(freq_data) || is.null(freq_data$quantiles)) next
      
      # Extract L-moments (simplified approach like working code)
      lmr <- freq_data$lmoments

      safe_round <- function(val, digits = 6) {
        if (is.null(val) || length(val) == 0) {
          return(NULL)
        }
        # Try to convert to numeric and check if it worked
        tryCatch({
          num_val <- as.numeric(val)
          if (is.na(num_val)) {
            return(NULL)
          }
          return(round(num_val, digits))
        }, error = function(e) {
          return(NULL)
        })
      }

      # For lmom.ub() output, L-moments are in the first 4 elements
      lmom_l1 <- safe_sql_val(safe_round(if(!is.null(lmr) && length(lmr) >= 1) lmr[1] else NULL))
      lmom_l2 <- safe_sql_val(safe_round(if(!is.null(lmr) && length(lmr) >= 2) lmr[2] else NULL))
      lmom_l3 <- safe_sql_val(safe_round(if(!is.null(lmr) && length(lmr) >= 3) lmr[3] else NULL))
      lmom_l4 <- safe_sql_val(safe_round(if(!is.null(lmr) && length(lmr) >= 4) lmr[4] else NULL))
      
      # L-moment ratios (tau3, tau4) - calculate from L-moments with better error handling
      tau3_val <- NULL
      tau4_val <- NULL
      
      if (!is.null(lmr) && length(lmr) >= 3) {
        l2_val <- if(length(lmr) >= 2) lmr[2] else NULL
        l3_val <- if(length(lmr) >= 3) lmr[3] else NULL
        l4_val <- if(length(lmr) >= 4) lmr[4] else NULL
        
        # Use tryCatch to safely calculate ratios
        tryCatch({
          if (!is.null(l2_val) && !is.null(l3_val)) {
            l2_num <- as.numeric(l2_val)
            l3_num <- as.numeric(l3_val)
            if (!is.na(l2_num) && !is.na(l3_num) && l2_num != 0) {
              tau3_val <- l3_num / l2_num
            }
          }
        }, error = function(e) {})
        
        tryCatch({
          if (!is.null(l2_val) && !is.null(l4_val)) {
            l2_num <- as.numeric(l2_val)
            l4_num <- as.numeric(l4_val)
            if (!is.na(l2_num) && !is.na(l4_num) && l2_num != 0) {
              tau4_val <- l4_num / l2_num
            }
          }
        }, error = function(e) {})
      }
      
      lmom_tau3 <- safe_sql_val(safe_round(tau3_val))
      lmom_tau4 <- safe_sql_val(safe_round(tau4_val))
      
      # Extract distribution parameters
      gev_params <- extract_params(lmr, "gev")
      lp3_params <- extract_params(lmr, "lp3") 
      ln3_params <- extract_params(lmr, "ln3")
      wak_params <- extract_params(lmr, "wakeby")
      glo_params <- extract_params(lmr, "glo")
      
      # Extract quantile flows (indices: 1=2yr, 2=5yr, 3=10yr, 4=20yr, 5=25yr, 6=50yr, 7=100yr, 8=200yr, 9=500yr, 10=1000yr)
      # Now including 20yr (index 4) in database schema
      quantiles <- freq_data$quantiles
      
      # Build INSERT query
      insert_query <- sprintf("
        INSERT INTO frequency_analysis (
          station_id, peak_type, data_source,
          l1_mean, l2_scale, l3_skew, l4_kurt, tau3_skew, tau4_kurt,
          gev_xi, gev_alpha, gev_kappa,
          gev_2yr, gev_5yr, gev_10yr, gev_20yr, gev_25yr, gev_50yr, gev_100yr, gev_200yr, gev_500yr, gev_1000yr,
          ln3_zeta, ln3_mulog, ln3_sigmalog,
          ln3_2yr, ln3_5yr, ln3_10yr, ln3_20yr, ln3_25yr, ln3_50yr, ln3_100yr, ln3_200yr, ln3_500yr, ln3_1000yr,
          lp3_mu, lp3_sigma, lp3_gamma,
          lp3_2yr, lp3_5yr, lp3_10yr, lp3_20yr, lp3_25yr, lp3_50yr, lp3_100yr, lp3_200yr, lp3_500yr, lp3_1000yr,
          wak_xi, wak_alpha, wak_beta, wak_gamma, wak_delta,
          wak_2yr, wak_5yr, wak_10yr, wak_20yr, wak_25yr, wak_50yr, wak_100yr, wak_200yr, wak_500yr, wak_1000yr,
          glo_xi, glo_alpha, glo_kappa,
          glo_2yr, glo_5yr, glo_10yr, glo_20yr, glo_25yr, glo_50yr, glo_100yr, glo_200yr, glo_500yr, glo_1000yr
        ) VALUES (
          %d, '%s', 'original',
          %s, %s, %s, %s, %s, %s,
          %s, %s, %s,
          %s, %s, %s, %s, %s, %s, %s, %s, %s, %s,
          %s, %s, %s,
          %s, %s, %s, %s, %s, %s, %s, %s, %s, %s,
          %s, %s, %s,
          %s, %s, %s, %s, %s, %s, %s, %s, %s, %s,
          %s, %s, %s, %s, %s,
          %s, %s, %s, %s, %s, %s, %s, %s, %s, %s,
          %s, %s, %s,
          %s, %s, %s, %s, %s, %s, %s, %s, %s, %s
        )
      ", station_id, data_type,
         # L-moments
         lmom_l1, lmom_l2, lmom_l3, lmom_l4, lmom_tau3, lmom_tau4,
         # GEV parameters
         safe_sql_val(gev_params$xi), safe_sql_val(gev_params$alpha), safe_sql_val(gev_params$kappa),
         # GEV flows (now including 20yr at index 4)
         safe_sql_val(if("gev" %in% names(quantiles)) quantiles$gev[1] else NULL),
         safe_sql_val(if("gev" %in% names(quantiles)) quantiles$gev[2] else NULL),
         safe_sql_val(if("gev" %in% names(quantiles)) quantiles$gev[3] else NULL),
         safe_sql_val(if("gev" %in% names(quantiles)) quantiles$gev[4] else NULL),
         safe_sql_val(if("gev" %in% names(quantiles)) quantiles$gev[5] else NULL),
         safe_sql_val(if("gev" %in% names(quantiles)) quantiles$gev[6] else NULL),
         safe_sql_val(if("gev" %in% names(quantiles)) quantiles$gev[7] else NULL),
         safe_sql_val(if("gev" %in% names(quantiles)) quantiles$gev[8] else NULL),
         safe_sql_val(if("gev" %in% names(quantiles)) quantiles$gev[9] else NULL),
         safe_sql_val(if("gev" %in% names(quantiles)) quantiles$gev[10] else NULL),
         # LN3 parameters
         safe_sql_val(ln3_params$zeta), safe_sql_val(ln3_params$mulog), safe_sql_val(ln3_params$sigmalog),
         # LN3 flows (now including 20yr at index 4)
         safe_sql_val(if("ln3" %in% names(quantiles)) quantiles$ln3[1] else NULL),
         safe_sql_val(if("ln3" %in% names(quantiles)) quantiles$ln3[2] else NULL),
         safe_sql_val(if("ln3" %in% names(quantiles)) quantiles$ln3[3] else NULL),
         safe_sql_val(if("ln3" %in% names(quantiles)) quantiles$ln3[4] else NULL),
         safe_sql_val(if("ln3" %in% names(quantiles)) quantiles$ln3[5] else NULL),
         safe_sql_val(if("ln3" %in% names(quantiles)) quantiles$ln3[6] else NULL),
         safe_sql_val(if("ln3" %in% names(quantiles)) quantiles$ln3[7] else NULL),
         safe_sql_val(if("ln3" %in% names(quantiles)) quantiles$ln3[8] else NULL),
         safe_sql_val(if("ln3" %in% names(quantiles)) quantiles$ln3[9] else NULL),
         safe_sql_val(if("ln3" %in% names(quantiles)) quantiles$ln3[10] else NULL),
         # LP3 parameters
         safe_sql_val(lp3_params$mu), safe_sql_val(lp3_params$sigma), safe_sql_val(lp3_params$gamma),
         # LP3 flows (now including 20yr at index 4)
         safe_sql_val(if("lp3" %in% names(quantiles)) quantiles$lp3[1] else NULL),
         safe_sql_val(if("lp3" %in% names(quantiles)) quantiles$lp3[2] else NULL),
         safe_sql_val(if("lp3" %in% names(quantiles)) quantiles$lp3[3] else NULL),
         safe_sql_val(if("lp3" %in% names(quantiles)) quantiles$lp3[4] else NULL),
         safe_sql_val(if("lp3" %in% names(quantiles)) quantiles$lp3[5] else NULL),
         safe_sql_val(if("lp3" %in% names(quantiles)) quantiles$lp3[6] else NULL),
         safe_sql_val(if("lp3" %in% names(quantiles)) quantiles$lp3[7] else NULL),
         safe_sql_val(if("lp3" %in% names(quantiles)) quantiles$lp3[8] else NULL),
         safe_sql_val(if("lp3" %in% names(quantiles)) quantiles$lp3[9] else NULL),
         safe_sql_val(if("lp3" %in% names(quantiles)) quantiles$lp3[10] else NULL),
         # Wakeby parameters
         safe_sql_val(wak_params$xi), safe_sql_val(wak_params$alpha), safe_sql_val(wak_params$beta), 
         safe_sql_val(wak_params$gamma), safe_sql_val(wak_params$delta),
         # Wakeby flows (now including 20yr at index 4) - Note: use "wakeby" not "wak"
         safe_sql_val(if("wakeby" %in% names(quantiles)) quantiles$wakeby[1] else NULL),
         safe_sql_val(if("wakeby" %in% names(quantiles)) quantiles$wakeby[2] else NULL),
         safe_sql_val(if("wakeby" %in% names(quantiles)) quantiles$wakeby[3] else NULL),
         safe_sql_val(if("wakeby" %in% names(quantiles)) quantiles$wakeby[4] else NULL),
         safe_sql_val(if("wakeby" %in% names(quantiles)) quantiles$wakeby[5] else NULL),
         safe_sql_val(if("wakeby" %in% names(quantiles)) quantiles$wakeby[6] else NULL),
         safe_sql_val(if("wakeby" %in% names(quantiles)) quantiles$wakeby[7] else NULL),
         safe_sql_val(if("wakeby" %in% names(quantiles)) quantiles$wakeby[8] else NULL),
         safe_sql_val(if("wakeby" %in% names(quantiles)) quantiles$wakeby[9] else NULL),
         safe_sql_val(if("wakeby" %in% names(quantiles)) quantiles$wakeby[10] else NULL),
         # GLO parameters
         safe_sql_val(glo_params$xi), safe_sql_val(glo_params$alpha), safe_sql_val(glo_params$kappa),
         # GLO flows (now including 20yr at index 4)
         safe_sql_val(if("glo" %in% names(quantiles)) quantiles$glo[1] else NULL),
         safe_sql_val(if("glo" %in% names(quantiles)) quantiles$glo[2] else NULL),
         safe_sql_val(if("glo" %in% names(quantiles)) quantiles$glo[3] else NULL),
         safe_sql_val(if("glo" %in% names(quantiles)) quantiles$glo[4] else NULL),
         safe_sql_val(if("glo" %in% names(quantiles)) quantiles$glo[5] else NULL),
         safe_sql_val(if("glo" %in% names(quantiles)) quantiles$glo[6] else NULL),
         safe_sql_val(if("glo" %in% names(quantiles)) quantiles$glo[7] else NULL),
         safe_sql_val(if("glo" %in% names(quantiles)) quantiles$glo[8] else NULL),
         safe_sql_val(if("glo" %in% names(quantiles)) quantiles$glo[9] else NULL),
         safe_sql_val(if("glo" %in% names(quantiles)) quantiles$glo[10] else NULL))
      
      dbExecute(con, insert_query)
    }
    
    log_message("  Database: Frequency analysis results saved successfully")
    return(TRUE)
    
  }, error = function(e) {
    log_message(paste("  ERROR saving frequency analysis:", e$message))
    return(FALSE)
  })
}

# Function to save adjusted peak flows to database
save_adjusted_peak_flows <- function(con, station_id, adjusted_data) {
  tryCatch({
    log_message("  Saving adjusted peak flows to database...")
    
    # Delete existing adjusted flows for this station
    dbExecute(con, sprintf("DELETE FROM adjusted_peak_flows WHERE station_id = %d", station_id))
    
    # Check if adjusted_data is in the expected format
    if (is.null(adjusted_data)) {
      log_message("  No adjusted data to save")
      return(TRUE)
    }
    
    # Handle different data structures from refactored script
    if (is.list(adjusted_data) && !is.data.frame(adjusted_data)) {
      # This is the structure from our refactored script
      log_message("  Adjusted data in list format - extracting detrending information")
      
      # Extract detrending information only (minimal save for now)
      detrended_daily <- ifelse(is.null(adjusted_data$daily$detrended), FALSE, adjusted_data$daily$detrended)
      detrended_inst <- ifelse(is.null(adjusted_data$instantaneous$detrended), FALSE, adjusted_data$instantaneous$detrended)
      
      # Create a simple record for tracking detrending status
      simple_query <- sprintf("
        INSERT INTO adjusted_peak_flows 
        (station_id, year, daily_adjustment_type, inst_adjustment_type)
        VALUES (%d, %d, '%s', '%s')
      ", station_id, 
         as.integer(format(Sys.Date(), "%Y")),  # Use current year as placeholder
         ifelse(detrended_daily, "detrended", "none"),
         ifelse(detrended_inst, "detrended", "none"))
      
      dbExecute(con, simple_query)
      log_message("  Database: Saved detrending status record")
      return(TRUE)
    }
    
    # Handle data frame format (if coming from original script structure)
    if (is.data.frame(adjusted_data)) {
      # Insert adjusted peak flows data
      for (i in 1:nrow(adjusted_data)) {
        insert_query <- sprintf("
          INSERT INTO adjusted_peak_flows 
          (station_id, year, original_daily_flow, original_instant_flow, 
           adj_daily_flow, adj_instant_flow, daily_adjustment_type, inst_adjustment_type,
           daily_trend_removed, inst_trend_removed)
          VALUES (%d, %d, %s, %s, %s, %s, '%s', '%s', %s, %s)
        ", station_id, 
           adjusted_data$year[i],
           ifelse(is.na(adjusted_data$original_daily[i]), "NULL", adjusted_data$original_daily[i]),
           ifelse(is.na(adjusted_data$original_instant[i]), "NULL", adjusted_data$original_instant[i]),
           ifelse(is.na(adjusted_data$adj_daily[i]), "NULL", adjusted_data$adj_daily[i]),
           ifelse(is.na(adjusted_data$adj_instant[i]), "NULL", adjusted_data$adj_instant[i]),
           ifelse(is.null(adjusted_data$daily_adj_type[i]) || is.na(adjusted_data$daily_adj_type[i]), "none", adjusted_data$daily_adj_type[i]),
           ifelse(is.null(adjusted_data$inst_adj_type[i]) || is.na(adjusted_data$inst_adj_type[i]), "none", adjusted_data$inst_adj_type[i]),
           ifelse(is.na(adjusted_data$daily_trend_removed[i]), "NULL", adjusted_data$daily_trend_removed[i]),
           ifelse(is.na(adjusted_data$inst_trend_removed[i]), "NULL", adjusted_data$inst_trend_removed[i]))
        
        dbExecute(con, insert_query)
      }
      
      log_message(paste("  Database: Saved", nrow(adjusted_data), "adjusted peak flow records"))
      return(TRUE)
    }
    
    log_message("  No adjusted data in recognized format")
    return(TRUE)
    
  }, error = function(e) {
    log_message(paste("  ERROR saving adjusted peak flows:", e$message))
    return(FALSE)
  })
}

# Function to save filled instantaneous peaks to database
save_filled_peaks <- function(con, station_id, filled_data) {
  tryCatch({
    log_message("  Saving filled instantaneous peaks to database...")
    
    # Delete existing filled peaks for this station
    dbExecute(con, sprintf("DELETE FROM filled_instantaneous_peaks WHERE station_id = %d", station_id))
    
    if (is.null(filled_data)) {
      log_message("  No filled data to save")
      return(TRUE)
    }
    
    # Check if it's a data frame with the expected structure
    if (is.data.frame(filled_data) && nrow(filled_data) > 0) {
      # Insert filled peaks data
      for (i in 1:nrow(filled_data)) {
        # Safely determine if data was filled
        original_inst <- if("original_instant" %in% names(filled_data)) filled_data$original_instant[i] else NA
        filled_inst <- if("filled_instant" %in% names(filled_data)) filled_data$filled_instant[i] else 
                      if("peak" %in% names(filled_data)) filled_data$peak[i] else 
                      if("instantaneous_peak" %in% names(filled_data)) filled_data$instantaneous_peak[i] else NA
        daily_pk <- if("daily_peak" %in% names(filled_data)) filled_data$daily_peak[i] else NA
        yr <- if("year" %in% names(filled_data)) filled_data$year[i] else i + 1999  # fallback year
        
        is_filled <- is.na(original_inst) && !is.na(filled_inst)
        
        insert_query <- sprintf("
          INSERT INTO filled_instantaneous_peaks 
          (station_id, year, instantaneous_peak, daily_peak, is_filled)
          VALUES (%d, %d, %s, %s, %s)
        ", station_id, 
           yr,
           ifelse(is.na(filled_inst), "NULL", filled_inst),
           ifelse(is.na(daily_pk), "NULL", daily_pk),
           ifelse(is_filled, "TRUE", "FALSE"))
        
        dbExecute(con, insert_query)
      }
      
      log_message(paste("  Database: Saved", nrow(filled_data), "filled peak records"))
      return(TRUE)
    }
    
    log_message("  No filled data in recognized format")
    return(TRUE)
    
  }, error = function(e) {
    log_message(paste("  ERROR saving filled peaks:", e$message))
    return(FALSE)
  })
}

# Function to update analysis completion status
update_analysis_completion_flags <- function(con, station_id, status, message) {
  tryCatch({
    # For now, we'll add this info to a simple completion log table
    # You could create a separate table or add to existing tables
    log_message(paste("  Database: Analysis completion status:", status, "-", message))
    return(TRUE)
    
  }, error = function(e) {
    log_message(paste("  ERROR updating completion status:", e$message))
    return(FALSE)
  })
}

save_analysis_results <- function(con, station_id, station_number, analysis_results) {
  # Save regression results
  if (!is.null(analysis_results$regression_stats)) {
    save_regression_analysis(con, station_id, analysis_results$regression_stats)
  }
  
  # Save stationarity results
  if (!is.null(analysis_results$stationarity_results)) {
    save_stationarity_analysis(con, station_id, analysis_results$stationarity_results)
  }
  
  # Save frequency analysis results
  if (!is.null(analysis_results$frequency_results)) {
    save_frequency_analysis(con, station_id, analysis_results$frequency_results)
  }
  
  # Save adjusted datasets
  if (!is.null(analysis_results$adjusted_data)) {
    save_adjusted_peak_flows(con, station_id, analysis_results$adjusted_data)
  }
  
  # Save filled instantaneous peaks
  if (!is.null(analysis_results$filled_data)) {
    save_filled_peaks(con, station_id, analysis_results$filled_data)
  }
  
  # Update summary table
  update_analysis_completion_flags(con, station_id, "completed", "Full analysis completed")
}

# ============================================================================
# MAIN ANALYSIS ORCHESTRATION FUNCTION
# ============================================================================

analyze_station <- function(con, station_number, station_id) {
  log_message(paste("=== ANALYZING STATION:", station_number, "(ID:", station_id, ") ==="))
  
  tryCatch({
    # Step 1: Data Retrieval
    log_message("Step 1: Retrieving data...")
    station_data <- get_station_data(con, station_number, station_id)
    
    # Step 2: Data Validation
    log_message("Step 2: Validating data sufficiency...")
    log_message(paste("  Daily records:", nrow(station_data$daily), "years"))
    log_message(paste("  Instantaneous records:", nrow(station_data$instantaneous), "years"))
    
    analysis_plan <- validate_data_sufficiency(station_data$instantaneous, station_data$daily)
    log_message(paste("  Sufficient for analysis:", analysis_plan$sufficient_for_analysis))
    log_message(paste("  Do daily FFA:", analysis_plan$do_daily_ffa))
    log_message(paste("  Do instantaneous FFA:", analysis_plan$do_inst_ffa))
    
    if (analysis_plan$daily_only) {
      log_message("  Analysis type: Daily-only")
    } else if (analysis_plan$inst_only) {
      log_message("  Analysis type: Instantaneous-only")
    } else if (analysis_plan$both_datasets) {
      log_message("  Analysis type: Both daily and instantaneous")
    }
    
    if (!analysis_plan$sufficient_for_analysis) {
      log_message("SKIPPING: Insufficient data for analysis")
      update_analysis_completion_flags(con, station_data$station_id, "insufficient_data", 
                                     paste("Daily:", analysis_plan$daily_years, "Inst:", analysis_plan$inst_years))
      return(FALSE)
    }
    
    # Step 3: Regression and Gap Filling
    log_message("Step 3: Regression analysis and gap filling...")
    regression_results <- perform_regression_analysis(station_data$instantaneous, station_data$daily, analysis_plan)
    
    # Step 4: Stationarity Analysis
    log_message("Step 4: Stationarity and trend analysis...")
    
    # Prepare data based on analysis plan
    if (analysis_plan$inst_only) {
      log_message("  Running instantaneous-only analysis")
      inst_peaks <- station_data$instantaneous$peak
      daily_peaks <- c()  # Empty for inst-only
    } else {
      inst_peaks <- if(analysis_plan$do_inst_ffa) regression_results$filled_data$peak else c()
      daily_peaks <- station_data$daily$peak
    }
    
    stationarity_results <- perform_stationarity_analysis(inst_peaks, daily_peaks, station_number)
    
    # Step 5: Apply Detrending if needed
    log_message("Step 5: Applying detrending if significant trends detected...")
    detrended_daily <- if(analysis_plan$do_daily_ffa) apply_detrending(daily_peaks, stationarity_results$trend_slope_daily, "daily") else list(detrended_data = c(), detrending_applied = FALSE)
    detrended_inst <- if(analysis_plan$do_inst_ffa) apply_detrending(inst_peaks, stationarity_results$trend_slope_inst, "instantaneous") else list(detrended_data = c(), detrending_applied = FALSE)
    
    # Step 6: Frequency Analysis
    log_message("Step 6: Frequency analysis...")
    prob <- c(0.5, 0.8, 0.9, 0.95, 0.96, 0.98, 0.99, 0.995, 0.998, 0.999)
    
    # Use detrended data if detrending was applied
    final_daily_data <- if(analysis_plan$do_daily_ffa && detrended_daily$detrending_applied) detrended_daily$detrended_data else daily_peaks
    final_inst_data <- if(analysis_plan$do_inst_ffa && detrended_inst$detrending_applied) detrended_inst$detrended_data else inst_peaks
    
    # Calculate L-moments
    lmr_daily <- if(analysis_plan$do_daily_ffa) calculate_lmoments(final_daily_data, "daily") else NULL
    lmr_inst <- if(analysis_plan$do_inst_ffa) calculate_lmoments(final_inst_data, "instantaneous") else NULL
    
    # Perform frequency analysis
    freq_daily <- if(!is.null(lmr_daily)) perform_frequency_analysis(final_daily_data, lmr_daily, prob, "daily") else NULL
    freq_inst <- if(!is.null(lmr_inst)) perform_frequency_analysis(final_inst_data, lmr_inst, prob, "instantaneous") else NULL
    
    # Calculate return periods
    rp_daily <- if(!is.null(lmr_daily)) calculate_return_periods(final_daily_data, lmr_daily, "daily") else NULL
    rp_inst <- if(!is.null(lmr_inst)) calculate_return_periods(final_inst_data, lmr_inst, "instantaneous") else NULL
    
    # Step 7: Save Results
    log_message("Step 7: Saving results to database...")
    log_message(paste("  Using station_id:", station_data$station_id, "for station:", station_number))
    analysis_results <- list(
      regression_stats = regression_results$regression_stats,
      stationarity_results = stationarity_results,
      frequency_results = list(
        daily = list(quantiles = freq_daily, return_periods = rp_daily, lmoments = lmr_daily),
        instantaneous = list(quantiles = freq_inst, return_periods = rp_inst, lmoments = lmr_inst)
      ),
      adjusted_data = list(
        daily = list(original = daily_peaks, adjusted = final_daily_data, detrended = detrended_daily$detrending_applied),
        instantaneous = list(original = inst_peaks, adjusted = final_inst_data, detrended = detrended_inst$detrending_applied)
      ),
      filled_data = regression_results$filled_peaks_data
    )
    
    save_analysis_results(con, station_data$station_id, station_number, analysis_results)
    
    log_message(paste("Analysis completed successfully for station", station_number))
    return(TRUE)
    
  }, error = function(e) {
    error_msg <- paste("Error analyzing station", station_number, ":", e$message)
    log_message(error_msg)
    log_message(paste("Stack trace:", paste(traceback(), collapse = " -> ")))
    if (exists("station_data") && !is.null(station_data$station_id)) {
      update_analysis_completion_flags(con, station_data$station_id, "error", paste("Analysis error:", e$message))
    }
    return(FALSE)
  })
}

# ============================================================================
# MAIN EXECUTION WITH COMPREHENSIVE LOGGING
# ============================================================================

if (!exists("skip_main_execution")) {
  # Set up logging
  log_file <- paste0("frequency_analysis_log_", format(Sys.time(), "%Y%m%d_%H%M%S"), ".txt")
  log_path <- file.path(getwd(), log_file)
  
  # Function to log messages to both console and file
  log_message <- function(message) {
    timestamp <- format(Sys.time(), "%Y-%m-%d %H:%M:%S")
    log_entry <- paste0("[", timestamp, "] ", message)
    print(log_entry)
    
    # Write to file and force flush to disk immediately
    log_file_conn <- file(log_path, "a")
    cat(log_entry, "\n", file = log_file_conn)
    close(log_file_conn)
  }
  
  log_message("=== STARTING REFACTORED FREQUENCY ANALYSIS ===")
  log_message(paste("Log file:", log_path))
  
  # Database connection
  log_message("Connecting to database...")
  tryCatch({
    drv <- RPostgres::Postgres()
    con <- dbConnect(drv, dbname = "wsc", user = "postgres", password = "postgres", host = "localhost", port = 5432)
    log_message("Database connection successful")
  }, error = function(e) {
    log_message(paste("Database connection failed:", e$message))
    stop("Cannot proceed without database connection")
  })
  
  # Create analysis tables if they don't exist
  log_message("Setting up database tables...")
  tryCatch({
    create_analysis_tables(con)
    log_message("Database tables ready")
  }, error = function(e) {
    log_message(paste("Error creating tables:", e$message))
    stop("Cannot proceed without database tables")
  })
  
  # Auto-select BC for this analysis
  selected_province <- "BC"
  log_message(paste("Selected province:", selected_province))
  
  # Get BC stations
  log_message("Querying BC stations...")
  stations_query <- paste0("
    SELECT s.station_number, s.id as station_id,
           COUNT(DISTINCT a.year) as daily_years,
           COUNT(DISTINCT i.year) as inst_years
    FROM stations s
    LEFT JOIN annual_statistics a ON s.id = a.station_id AND a.data_type = 'Q'
    LEFT JOIN annual_instant_peaks i ON s.id = i.station_id AND i.data_type = 'Q' AND i.peak_code = 'H'
    WHERE s.prov = '", selected_province, "'
    GROUP BY s.station_number, s.id
    HAVING COUNT(DISTINCT a.year) >= 10 OR COUNT(DISTINCT i.year) >= 10
    ORDER BY s.station_number
  ")
  
  tryCatch({
    stations_data <- dbGetQuery(con, stations_query)
    log_message(paste("Found", nrow(stations_data), "BC stations with sufficient data"))
    
    # Log first few station numbers for verification
    if (nrow(stations_data) > 0) {
      log_message(paste("First 5 stations:", paste(head(stations_data$station_number, 5), collapse = ", ")))
    }
  }, error = function(e) {
    log_message(paste("Error querying stations:", e$message))
    stop("Cannot proceed without station list")
  })
  
  # Process all stations
  log_message(paste("Processing all", nrow(stations_data), "stations"))
  
  successful_count <- 0
  failed_stations <- c()
  
  for (i in 1:nrow(stations_data)) {
    stn <- stations_data$station_number[i]
    stn_id <- stations_data$station_id[i]
    log_message(paste("=== PROCESSING STATION", i, "of", nrow(stations_data), ":", stn, "(ID:", stn_id, ") ==="))
    
    success <- analyze_station(con, stn, stn_id)
    if (success) {
      successful_count <- successful_count + 1
      log_message(paste("SUCCESS: Station", stn, "completed"))
    } else {
      failed_stations <- c(failed_stations, stn)
      log_message(paste("FAILED: Station", stn, "encountered errors"))
    }
  }
  
  log_message("=== ANALYSIS COMPLETE ===")
  log_message(paste("Successfully processed:", successful_count, "stations"))
  log_message(paste("Failed:", nrow(stations_data) - successful_count, "stations"))
  if (length(failed_stations) > 0) {
    log_message(paste("Failed stations:", paste(head(failed_stations, 20), collapse = ", ")))
    if (length(failed_stations) > 20) {
      log_message(paste("... and", length(failed_stations) - 20, "more failed stations"))
    }
  }
  
  dbDisconnect(con)
  log_message("Database connection closed")
  log_message(paste("Complete log saved to:", log_path))
}