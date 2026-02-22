# =================================================================
# MICROPLASTICS AND PARASITES ANALYSIS - COMPLETE WORKFLOW
# =================================================================
# Author: Pedro Morais
# Date: 2026-01-17
# 
# This script performs comprehensive statistical analysis of 
# microplastic-parasite relationships in two Sardinella species.
#
# Analysis Pipeline:
#   1.Data loading and preparation
#   2.Outlier detection (IQR + MAD methods)
#   3.Zero-inflation assessment
#   4.Standard regression models (WITH and WITHOUT outliers)
#   5.Zero-inflated models (ZIP, ZINB, Hurdle)
#   6.Best approach recommendations
#   7.Visualization (multiple plot sets)
#   8.Comprehensive reporting
# =================================================================

# -----------------------------------------------------------------
# SECTION 1: SETUP AND LIBRARIES
# -----------------------------------------------------------------

# Load required libraries
library(readxl)      # Excel file reading
library(ggplot2)     # Plotting
library(dplyr)       # Data manipulation
library(tidyr)       # Data tidying
library(gridExtra)   # Multiple plots arrangement
library(grid)        # Grid graphics
library(scales)      # Scale functions
library(MASS)        # Negative binomial models
library(pscl)        # Zero-inflated models
library(AER)         # Dispersion tests
library(lmtest)      # Likelihood ratio tests

# Output directory for Script 4
out4 <- "output/Script_4"
if (!dir.exists(out4)) dir.create(out4, recursive = TRUE)

# Display startup message
cat("=================================================================\n")
cat("MICROPLASTIC-PARASITE ANALYSIS - COMPLETE WORKFLOW\n")
cat("=================================================================\n\n")
cat("Date: 2026-01-16\n")
cat("Analyst: Pedro-Morais-76\n\n")

# -----------------------------------------------------------------
# SECTION 2: DATA LOADING AND PREPARATION
# -----------------------------------------------------------------

cat("Loading and preparing data...\n")

# Read data from Excel file
data <- read_excel("data/raw/Sardinella_Microplastics_Data.xlsx", sheet = 1)

# Rename columns for easier handling
colnames(data)[2: 8] <- c("Species", "Fibers", "Fragments", "Nematodes", 
                          "Trematodes", "Total_Length", "Total_Weight")

# Calculate derived variables
data <- data %>%
  mutate(
    Total_MP = Fibers + Fragments,
    Total_Parasites = Nematodes + Trematodes
  )

# Split data by species
data_SM <- data %>% filter(Species == "SM")
data_SA <- data %>% filter(Species == "SA")

cat("  Data loaded successfully\n")
cat("  S.maderensis samples:", nrow(data_SM), "\n")
cat("  S.aurita samples:", nrow(data_SA), "\n\n")

# -----------------------------------------------------------------
# SECTION 3: UTILITY FUNCTIONS
# -----------------------------------------------------------------

# Function to detect outliers using IQR or MAD methods
detect_outliers <- function(x, method = "IQR") {
  if(length(x) < 4 || all(is.na(x))) {
    return(rep(FALSE, length(x)))
  }
  
  x_clean <- x[!is.na(x)]
  if(length(x_clean) < 4) {
    return(rep(FALSE, length(x)))
  }
  
  outliers <- rep(FALSE, length(x))
  
  if(method == "IQR") {
    Q1 <- quantile(x_clean, 0.25, na.rm = TRUE)
    Q3 <- quantile(x_clean, 0.75, na.rm = TRUE)
    IQR_val <- Q3 - Q1
    lower_bound <- Q1 - 1.5 * IQR_val
    upper_bound <- Q3 + 1.5 * IQR_val
    outliers <- ! is.na(x) & (x < lower_bound | x > upper_bound)
  } else if(method == "MAD") {
    median_x <- median(x_clean, na.rm = TRUE)
    mad_x <- mad(x_clean, na.rm = TRUE)
    if(mad_x > 0) {
      modified_z <- abs(0.6745 * (x - median_x) / mad_x)
      outliers <- !is.na(modified_z) & modified_z > 3.5
    }
  }
  
  return(outliers)
}

# Function to analyze zero inflation
analyze_zero_inflation <- function(data, var_name) {
  values <- data[[var_name]]
  values_clean <- values[!is.na(values)]
  
  n_total <- length(values_clean)
  n_zeros <- sum(values_clean == 0)
  prop_zeros <- n_zeros / n_total
  
  if(n_total > 0 && mean(values_clean, na.rm = TRUE) > 0) {
    lambda <- mean(values_clean, na.rm = TRUE)
    expected_zeros <- dpois(0, lambda)
    zero_inflated <- prop_zeros > (expected_zeros + 0.1)
  } else {
    expected_zeros <- NA
    zero_inflated <- FALSE
  }
  
  return(list(
    variable = var_name,
    n_total = n_total,
    n_zeros = n_zeros,
    prop_zeros = prop_zeros,
    expected_zeros = expected_zeros,
    zero_inflated = zero_inflated
  ))
}

# Function to assess statistical significance
assess_significance <- function(result) {
  r2_significant <- ! is.na(result$r_squared) && result$r_squared > 0.1
  p_significant <- !is.na(result$p_value) && result$p_value < 0.05
  overall_significant <- r2_significant && p_significant
  
  return(list(
    r2_significant = r2_significant,
    p_significant = p_significant,
    overall_significant = overall_significant
  ))
}

# Function to determine axis limits
get_axis_limits <- function(data_vector) {
  min_val <- min(data_vector, na.rm = TRUE)
  max_val <- max(data_vector, na.rm = TRUE)
  
  if(min_val >= 0 && max_val <= 1) {
    return(list(
      limits = c(-0.25, 1.25),
      breaks = c(0, 1),
      use_special = TRUE
    ))
  } else {
    return(list(
      limits = NULL,
      breaks = waiver(),
      use_special = FALSE
    ))
  }
}

# -----------------------------------------------------------------
# SECTION 4: OUTLIER DETECTION AND ZERO-INFLATION ASSESSMENT
# -----------------------------------------------------------------

cat("STEP 1: Outlier detection and zero-inflation assessment...\n")

# Function to identify outliers in dataset
identify_outliers_in_data <- function(species_data, species_name) {
  
  variables <- c("Fibers", "Fragments", "Nematodes", "Trematodes", 
                 "Total_Parasites", "Total_MP", "Total_Length", "Total_Weight")
  
  outlier_summary <- list()
  zero_inflation_summary <- list()
  
  outlier_mask <- matrix(FALSE, nrow = nrow(species_data), ncol = length(variables))
  colnames(outlier_mask) <- variables
  
  for(i in 1:length(variables)) {
    var <- variables[i]
    
    outliers_iqr <- detect_outliers(species_data[[var]], method = "IQR")
    outliers_mad <- detect_outliers(species_data[[var]], method = "MAD")
    
    outlier_mask[, var] <- outliers_iqr & outliers_mad
    
    outlier_summary[[var]] <- list(
      variable = var,
      n_outliers_iqr = sum(outliers_iqr, na.rm = TRUE),
      n_outliers_mad = sum(outliers_mad, na.rm = TRUE),
      n_outliers_both = sum(outlier_mask[, var], na.rm = TRUE),
      outlier_values = species_data[[var]][outlier_mask[, var]],
      outlier_indices = which(outlier_mask[, var])
    )
    
    zero_inflation_summary[[var]] <- analyze_zero_inflation(species_data, var)
  }
  
  rows_with_outliers <- apply(outlier_mask, 1, any)
  
  species_data$is_outlier <- rows_with_outliers
  
  data_clean <- species_data[!rows_with_outliers, ]
  
  return(list(
    data_with_flags = species_data,
    data_clean = data_clean,
    outlier_summary = outlier_summary,
    zero_inflation_summary = zero_inflation_summary,
    n_total = nrow(species_data),
    n_outliers = sum(rows_with_outliers),
    n_clean = nrow(data_clean),
    outlier_indices = which(rows_with_outliers),
    outlier_mask = outlier_mask
  ))
}

# Apply outlier detection
outlier_analysis_SM <- identify_outliers_in_data(data_SM, "SM")
outlier_analysis_SA <- identify_outliers_in_data(data_SA, "SA")

cat("  S.maderensis:", outlier_analysis_SM$n_outliers, "outliers identified\n")
cat("  S.aurita:", outlier_analysis_SA$n_outliers, "outliers identified\n\n")

# -----------------------------------------------------------------
# SECTION 5: STANDARD REGRESSION MODELS
# -----------------------------------------------------------------

cat("STEP 2: Fitting standard regression models...\n")

# Function to fit multiple models and select the best one
fit_models <- function(x, y, x_name, y_name) {
  valid_data <- ! is.na(x) & !is.na(y) & is.finite(x) & is.finite(y)
  x <- x[valid_data]
  y <- y[valid_data]
  
  if(length(x) < 3) {
    return(list(
      x_name = x_name,
      y_name = y_name,
      best_model = "Insufficient data",
      r_squared = NA,
      adj_r_squared = NA,
      equation = NA,
      aic = NA,
      p_value = NA,
      n = length(x)
    ))
  }
  
  models <- list()
  
  # Linear model
  tryCatch({
    linear <- lm(y ~ x)
    sum_linear <- summary(linear)
    models$linear <- list(
      model = linear,
      name = "Linear",
      r_squared = sum_linear$r.squared,
      adj_r_squared = sum_linear$adj.r.squared,
      aic = AIC(linear),
      p_value = pf(sum_linear$fstatistic[1], sum_linear$fstatistic[2], 
                   sum_linear$fstatistic[3], lower.tail = FALSE),
      equation = paste0("y = ", round(coef(linear)[1], 3), " + ", 
                        round(coef(linear)[2], 3), "x")
    )
  }, error = function(e) NULL)
  
  # Quadratic model
  tryCatch({
    quadratic <- lm(y ~ x + I(x^2))
    sum_quad <- summary(quadratic)
    models$quadratic <- list(
      model = quadratic,
      name = "Quadratic",
      r_squared = sum_quad$r.squared,
      adj_r_squared = sum_quad$adj.r.squared,
      aic = AIC(quadratic),
      p_value = pf(sum_quad$fstatistic[1], sum_quad$fstatistic[2], 
                   sum_quad$fstatistic[3], lower.tail = FALSE),
      equation = paste0("y = ", round(coef(quadratic)[1], 3), " + ", 
                        round(coef(quadratic)[2], 3), "x + ",
                        round(coef(quadratic)[3], 3), "x²")
    )
  }, error = function(e) NULL)
  
  # Logarithmic model
  if(all(x > 0)) {
    tryCatch({
      logarithmic <- lm(y ~ log(x))
      sum_log <- summary(logarithmic)
      models$logarithmic <- list(
        model = logarithmic,
        name = "Logarithmic",
        r_squared = sum_log$r.squared,
        adj_r_squared = sum_log$adj.r.squared,
        aic = AIC(logarithmic),
        p_value = pf(sum_log$fstatistic[1], sum_log$fstatistic[2], 
                     sum_log$fstatistic[3], lower.tail = FALSE),
        equation = paste0("y = ", round(coef(logarithmic)[1], 3), " + ", 
                          round(coef(logarithmic)[2], 3), "log(x)")
      )
    }, error = function(e) NULL)
  }
  
  # Exponential model
  if(all(y > 0)) {
    tryCatch({
      exponential <- lm(log(y) ~ x)
      sum_exp <- summary(exponential)
      models$exponential <- list(
        model = exponential,
        name = "Exponential",
        r_squared = sum_exp$r.squared,
        adj_r_squared = sum_exp$adj.r.squared,
        aic = AIC(exponential),
        p_value = pf(sum_exp$fstatistic[1], sum_exp$fstatistic[2], 
                     sum_exp$fstatistic[3], lower.tail = FALSE),
        equation = paste0("ln(y) = ", round(coef(exponential)[1], 3), " + ", 
                          round(coef(exponential)[2], 3), "x")
      )
    }, error = function(e) NULL)
  }
  
  # Power model
  if(all(x > 0) & all(y > 0)) {
    tryCatch({
      power <- lm(log(y) ~ log(x))
      sum_pow <- summary(power)
      models$power <- list(
        model = power,
        name = "Power",
        r_squared = sum_pow$r.squared,
        adj_r_squared = sum_pow$adj.r.squared,
        aic = AIC(power),
        p_value = pf(sum_pow$fstatistic[1], sum_pow$fstatistic[2], 
                     sum_pow$fstatistic[3], lower.tail = FALSE),
        equation = paste0("ln(y) = ", round(coef(power)[1], 3), " + ", 
                          round(coef(power)[2], 3), "ln(x)")
      )
    }, error = function(e) NULL)
  }
  
  if(length(models) > 0) {
    aic_values <- sapply(models, function(m) m$aic)
    best_model_name <- names(which.min(aic_values))
    best_model <- models[[best_model_name]]
    
    return(list(
      x_name = x_name,
      y_name = y_name,
      best_model = best_model$name,
      best_model_object = best_model$model,
      r_squared = best_model$r_squared,
      adj_r_squared = best_model$adj_r_squared,
      equation = best_model$equation,
      aic = best_model$aic,
      p_value = best_model$p_value,
      n = length(x),
      all_models = models
    ))
  } else {
    return(list(
      x_name = x_name,
      y_name = y_name,
      best_model = "No valid model",
      best_model_object = NULL,
      r_squared = NA,
      adj_r_squared = NA,
      equation = NA,
      aic = NA,
      p_value = NA,
      n = length(x)
    ))
  }
}

# Function to perform all analyses for a species
analyze_species <- function(species_data, species_name) {
  
  results <- list()
  
  results[[1]] <- fit_models(species_data$Fibers, species_data$Nematodes, 
                             "Fibers", "Nematodes")
  results[[2]] <- fit_models(species_data$Fibers, species_data$Trematodes, 
                             "Fibers", "Trematodes")
  results[[3]] <- fit_models(species_data$Fibers, species_data$Total_Parasites, 
                             "Fibers", "Total_Parasites")
  results[[4]] <- fit_models(species_data$Fragments, species_data$Nematodes, 
                             "Fragments", "Nematodes")
  results[[5]] <- fit_models(species_data$Fragments, species_data$Trematodes, 
                             "Fragments", "Trematodes")
  results[[6]] <- fit_models(species_data$Fragments, species_data$Total_Parasites, 
                             "Fragments", "Total_Parasites")
  results[[7]] <- fit_models(species_data$Total_MP, species_data$Nematodes, 
                             "Total_MP", "Nematodes")
  results[[8]] <- fit_models(species_data$Total_MP, species_data$Trematodes, 
                             "Total_MP", "Trematodes")
  results[[9]] <- fit_models(species_data$Total_MP, species_data$Total_Parasites, 
                             "Total_MP", "Total_Parasites")
  results[[10]] <- fit_models(species_data$Total_Length, species_data$Total_Parasites, 
                              "Total_Length", "Total_Parasites")
  results[[11]] <- fit_models(species_data$Total_Weight, species_data$Total_Parasites, 
                              "Total_Weight", "Total_Parasites")
  results[[12]] <- fit_models(species_data$Total_Length, species_data$Total_Weight, 
                              "Total_Length", "Total_Weight")
  
  return(results)
}

# Perform analyses WITH outliers
results_SM_with <- analyze_species(outlier_analysis_SM$data_with_flags, "SM")
results_SA_with <- analyze_species(outlier_analysis_SA$data_with_flags, "SA")

# Perform analyses WITHOUT outliers
results_SM_without <- analyze_species(outlier_analysis_SM$data_clean, "SM")
results_SA_without <- analyze_species(outlier_analysis_SA$data_clean, "SA")

cat("  Standard regression models fitted\n\n")

# -----------------------------------------------------------------
# SECTION 6: ZERO-INFLATED MODELS
# -----------------------------------------------------------------

cat("STEP 3: Fitting zero-inflated models...\n")

# Function to fit zero-inflated models
fit_zi_models <- function(species_data, outcome_var, predictor_var, species_name) {
  
  # Remove missing values
  clean_data <- species_data[! is.na(species_data[[outcome_var]]) & 
                               !is.na(species_data[[predictor_var]]), ]
  
  n_obs <- nrow(clean_data)
  n_zeros <- sum(clean_data[[outcome_var]] == 0)
  prop_zeros <- n_zeros / n_obs
  
  # Prepare formulas
  formula_count <- as.formula(paste0(outcome_var, " ~ ", predictor_var))
  formula_zi <- as.formula(paste0(outcome_var, " ~ ", predictor_var, " | 1"))
  
  results <- list()
  
  # Model 1: Standard Poisson
  poisson_model <- tryCatch({
    glm(formula_count, data = clean_data, family = poisson)
  }, error = function(e) NULL)
  
  if(! is.null(poisson_model)) {
    results$poisson <- list(
      model = poisson_model,
      aic = AIC(poisson_model),
      bic = BIC(poisson_model),
      loglik = logLik(poisson_model)[1]
    )
  }
  
  # Model 2: Negative Binomial
  nb_model <- tryCatch({
    glm.nb(formula_count, data = clean_data)
  }, error = function(e) NULL)
  
  if(!is.null(nb_model)) {
    results$negbin <- list(
      model = nb_model,
      aic = AIC(nb_model),
      bic = BIC(nb_model),
      loglik = logLik(nb_model)[1]
    )
  }
  
  # Model 3: Zero-Inflated Poisson (ZIP)
  zip_model <- tryCatch({
    zeroinfl(formula_zi, data = clean_data, dist = "poisson")
  }, error = function(e) NULL)
  
  if(!is.null(zip_model)) {
    results$zip <- list(
      model = zip_model,
      aic = AIC(zip_model),
      bic = BIC(zip_model),
      loglik = logLik(zip_model)[1]
    )
  }
  
  # Model 4: Zero-Inflated Negative Binomial (ZINB)
  zinb_model <- tryCatch({
    zeroinfl(formula_zi, data = clean_data, dist = "negbin")
  }, error = function(e) NULL)
  
  if(!is.null(zinb_model)) {
    results$zinb <- list(
      model = zinb_model,
      aic = AIC(zinb_model),
      bic = BIC(zinb_model),
      loglik = logLik(zinb_model)[1]
    )
  }
  
  # Model 5:  Hurdle Poisson
  hurdle_pois_model <- tryCatch({
    hurdle(formula_zi, data = clean_data, dist = "poisson")
  }, error = function(e) NULL)
  
  if(!is.null(hurdle_pois_model)) {
    results$hurdle_pois <- list(
      model = hurdle_pois_model,
      aic = AIC(hurdle_pois_model),
      bic = BIC(hurdle_pois_model),
      loglik = logLik(hurdle_pois_model)[1]
    )
  }
  
  # Model 6: Hurdle Negative Binomial
  hurdle_nb_model <- tryCatch({
    hurdle(formula_zi, data = clean_data, dist = "negbin")
  }, error = function(e) NULL)
  
  if(!is.null(hurdle_nb_model)) {
    results$hurdle_nb <- list(
      model = hurdle_nb_model,
      aic = AIC(hurdle_nb_model),
      bic = BIC(hurdle_nb_model),
      loglik = logLik(hurdle_nb_model)[1]
    )
  }
  
  # Select best model
  if(length(results) > 0) {
    aic_values <- sapply(results, function(x) x$aic)
    best_model_name <- names(which.min(aic_values))
    best_model <- results[[best_model_name]]
    
    results$best_model_name <- best_model_name
    results$best_model <- best_model
  }
  
  results$outcome <- outcome_var
  results$predictor <- predictor_var
  results$species <- species_name
  results$n_obs <- n_obs
  results$n_zeros <- n_zeros
  results$prop_zeros <- prop_zeros
  
  return(results)
}

# Test relationships for zero-inflated models
test_relationships <- list(
  list(outcome = "Nematodes", predictor = "Fibers"),
  list(outcome = "Nematodes", predictor = "Total_MP"),
  list(outcome = "Trematodes", predictor = "Fibers"),
  list(outcome = "Trematodes", predictor = "Total_MP"),
  list(outcome = "Total_Parasites", predictor = "Fibers"),
  list(outcome = "Total_Parasites", predictor = "Total_MP")
)

# Fit zero-inflated models for both species
all_zi_models <- list()

for(species_name in c("SM", "SA")) {
  species_data <- if(species_name == "SM") data_SM else data_SA
  
  for(rel in test_relationships) {
    model_results <- fit_zi_models(species_data, rel$outcome, rel$predictor, species_name)
    all_zi_models[[paste0(species_name, "_", rel$outcome, "_", rel$predictor)]] <- model_results
  }
}

cat("  Zero-inflated models fitted\n\n")

# -----------------------------------------------------------------
# SECTION 7: BEST APPROACH DETERMINATION
# -----------------------------------------------------------------

cat("STEP 4: Determining best analytical approach for each variable pair...\n")

# Function to determine best approach for each variable pair
determine_best_approach <- function(species_data, outlier_analysis, 
                                    results_with, results_without, 
                                    zi_models, species_name) {
  
  recommendations <- list()
  
  # Define all variable pairs analyzed
  var_pairs <- list(
    list(x = "Fibers", y = "Nematodes", idx = 1),
    list(x = "Fibers", y = "Trematodes", idx = 2),
    list(x = "Fibers", y = "Total_Parasites", idx = 3),
    list(x = "Fragments", y = "Nematodes", idx = 4),
    list(x = "Fragments", y = "Trematodes", idx = 5),
    list(x = "Fragments", y = "Total_Parasites", idx = 6),
    list(x = "Total_MP", y = "Nematodes", idx = 7),
    list(x = "Total_MP", y = "Trematodes", idx = 8),
    list(x = "Total_MP", y = "Total_Parasites", idx = 9),
    list(x = "Total_Length", y = "Total_Parasites", idx = 10),
    list(x = "Total_Weight", y = "Total_Parasites", idx = 11),
    list(x = "Total_Length", y = "Total_Weight", idx = 12)
  )
  
  for(i in 1:length(var_pairs)) {
    pair <- var_pairs[[i]]
    
    # Initialize recommendation structure
    rec <- list()
    rec$pair_number <- i
    rec$x_variable <- pair$x
    rec$y_variable <- pair$y
    rec$species <- species_name
    
    # STEP 1: ASSESS OUTLIERS IN BOTH VARIABLES
    x_outliers <- outlier_analysis$outlier_summary[[pair$x]]
    y_outliers <- outlier_analysis$outlier_summary[[pair$y]]
    
    x_outlier_count <- x_outliers$n_outliers_both
    y_outlier_count <- y_outliers$n_outliers_both
    
    x_outlier_prop <- x_outlier_count / outlier_analysis$n_total
    y_outlier_prop <- y_outlier_count / outlier_analysis$n_total
    
    rec$x_outliers_detected <- x_outlier_count
    rec$y_outliers_detected <- y_outlier_count
    rec$x_outlier_proportion <- x_outlier_prop
    rec$y_outlier_proportion <- y_outlier_prop
    
    # Decision 1: Should outlier detection be implemented?
    if(x_outlier_prop > 0.05 || y_outlier_prop > 0.05) {
      rec$implement_outlier_detection <- "YES"
      rec$outlier_detection_reason <- paste0(
        "Outliers detected:  ", pair$x, " (", x_outlier_count, ", ", 
        round(x_outlier_prop*100, 1), "%), ", 
        pair$y, " (", y_outlier_count, ", ", round(y_outlier_prop*100, 1), "%)")
    } else {
      rec$implement_outlier_detection <- "NO"
      rec$outlier_detection_reason <- "Negligible outliers (<5%) in both variables"
    }
    
    # STEP 2: ASSESS ZERO-INFLATION IN Y VARIABLE
    y_zi <- outlier_analysis$zero_inflation_summary[[pair$y]]
    
    rec$y_zeros_count <- y_zi$n_zeros
    rec$y_zeros_proportion <- y_zi$prop_zeros
    rec$y_zero_inflated <- y_zi$zero_inflated
    
    # Decision 2: Should zero-inflation be implemented?
    if(y_zi$zero_inflated) {
      rec$implement_zero_inflation <- "YES"
      rec$zero_inflation_reason <- paste0(
        pair$y, " has ", y_zi$n_zeros, " zeros (", 
        round(y_zi$prop_zeros*100, 1), "%), exceeding Poisson expectation")
    } else if(y_zi$prop_zeros > 0.3) {
      rec$implement_zero_inflation <- "CONSIDER"
      rec$zero_inflation_reason <- paste0(
        pair$y, " has substantial zeros (", 
        round(y_zi$prop_zeros*100, 1), "%) but within Poisson expectation")
    } else {
      rec$implement_zero_inflation <- "NO"
      rec$zero_inflation_reason <- paste0(
        pair$y, " has acceptable zero proportion (", 
        round(y_zi$prop_zeros*100, 1), "%)")
    }
    
    # STEP 3: COMPARE WITH VS WITHOUT OUTLIERS
    result_with <- results_with[[pair$idx]]
    result_without <- results_without[[pair$idx]]
    
    sig_with <- assess_significance(result_with)
    sig_without <- assess_significance(result_without)
    
    rec$with_outliers_r2 <- result_with$r_squared
    rec$with_outliers_adj_r2 <- result_with$adj_r_squared
    rec$with_outliers_aic <- result_with$aic
    rec$with_outliers_pvalue <- result_with$p_value
    rec$with_outliers_significant <- sig_with$overall_significant
    rec$with_outliers_model <- result_with$best_model
    
    rec$without_outliers_r2 <- result_without$r_squared
    rec$without_outliers_adj_r2 <- result_without$adj_r_squared
    rec$without_outliers_aic <- result_without$aic
    rec$without_outliers_pvalue <- result_without$p_value
    rec$without_outliers_significant <- sig_without$overall_significant
    rec$without_outliers_model <- result_without$best_model
    
    # Calculate improvement metrics
    rec$r2_improvement <- result_without$r_squared - result_with$r_squared
    rec$aic_improvement <- result_with$aic - result_without$aic
    
    # Decision 3: Include or exclude outliers?
    if(rec$implement_outlier_detection == "NO") {
      rec$include_exclude_outliers <- "N/A (No outliers detected)"
      rec$outlier_decision_reason <- "Outlier detection not necessary"
      rec$recommended_model_type <- result_with$best_model
      rec$recommended_r2 <- result_with$r_squared
      rec$recommended_adj_r2 <- result_with$adj_r_squared
      rec$recommended_aic <- result_with$aic
      rec$recommended_pvalue <- result_with$p_value
    } else {
      # Compare models
      improvement_threshold_r2 <- 0.05
      improvement_threshold_aic <- 2
      
      if(rec$r2_improvement > improvement_threshold_r2 && 
         rec$aic_improvement > improvement_threshold_aic) {
        rec$include_exclude_outliers <- "EXCLUDE"
        rec$outlier_decision_reason <- paste0(
          "Excluding outliers improves model:  ΔR² = +", 
          round(rec$r2_improvement, 3), ", ΔAIC = ", 
          round(rec$aic_improvement, 2))
        rec$recommended_model_type <- result_without$best_model
        rec$recommended_r2 <- result_without$r_squared
        rec$recommended_adj_r2 <- result_without$adj_r_squared
        rec$recommended_aic <- result_without$aic
        rec$recommended_pvalue <- result_without$p_value
      } else if(rec$r2_improvement < -improvement_threshold_r2 && 
                rec$aic_improvement < -improvement_threshold_aic) {
        rec$include_exclude_outliers <- "INCLUDE"
        rec$outlier_decision_reason <- paste0(
          "Including outliers provides better model: ΔR² = ", 
          round(rec$r2_improvement, 3), ", ΔAIC = ", 
          round(rec$aic_improvement, 2))
        rec$recommended_model_type <- result_with$best_model
        rec$recommended_r2 <- result_with$r_squared
        rec$recommended_adj_r2 <- result_with$adj_r_squared
        rec$recommended_aic <- result_with$aic
        rec$recommended_pvalue <- result_with$p_value
      } else {
        rec$include_exclude_outliers <- "EITHER (minimal difference)"
        rec$outlier_decision_reason <- paste0(
          "Minimal difference between models: ΔR² = ", 
          round(rec$r2_improvement, 3), ", ΔAIC = ", 
          round(rec$aic_improvement, 2), ".Use WITH outliers for transparency.")
        rec$recommended_model_type <- result_with$best_model
        rec$recommended_r2 <- result_with$r_squared
        rec$recommended_adj_r2 <- result_with$adj_r_squared
        rec$recommended_aic <- result_with$aic
        rec$recommended_pvalue <- result_with$p_value
      }
    }
    
    # STEP 4: COMPARE STANDARD VS ZERO-INFLATED MODELS
    if(rec$implement_zero_inflation == "YES" || rec$implement_zero_inflation == "CONSIDER") {
      # Find corresponding zero-inflated model
      zi_key <- paste0(species_name, "_", pair$y, "_", pair$x)
      
      if(zi_key %in% names(zi_models)) {
        zi_result <- zi_models[[zi_key]]
        
        rec$zi_model_available <- TRUE
        rec$zi_best_model <- zi_result$best_model_name
        rec$zi_aic <- zi_result$best_model$aic
        rec$zi_n_zeros <- zi_result$n_zeros
        rec$zi_prop_zeros <- zi_result$prop_zeros
        
        # Compare AIC:  standard regression vs zero-inflated
        standard_aic <- rec$recommended_aic
        zi_aic <- zi_result$best_model$aic
        
        aic_diff <- standard_aic - zi_aic
        
        if(aic_diff > 2) {
          rec$final_model_recommendation <- toupper(zi_result$best_model_name)
          rec$final_recommendation_reason <- paste0(
            "Zero-inflated ", zi_result$best_model_name, 
            " model superior (ΔAIC = ", round(aic_diff, 2), 
            " vs standard regression)")
          
          # Compute McFadden pseudo-R2 and LR test p-value for the ZI model
          # We refit the null model from scratch (update() has scoping issues
          # because the original data variable is not available here)
          zi_best_model_obj <- zi_result$best_model$model
          zi_best_name <- zi_result$best_model_name
          
          zi_stats <- tryCatch({
            # Reconstruct the data used for fitting
            zi_data <- species_data[!is.na(species_data[[pair$y]]) & 
                                      !is.na(species_data[[pair$x]]), ]
            
            # Build null formula (intercept only) matching the model type
            null_formula_str <- paste0(pair$y, " ~ 1")
            null_formula_zi  <- as.formula(paste0(pair$y, " ~ 1 | 1"))
            
            # Fit null model with same distribution/ZI structure
            zi_null <- if(zi_best_name %in% c("zip")) {
              zeroinfl(null_formula_zi, data = zi_data, dist = "poisson")
            } else if(zi_best_name %in% c("zinb")) {
              zeroinfl(null_formula_zi, data = zi_data, dist = "negbin")
            } else if(zi_best_name %in% c("hurdle_pois")) {
              hurdle(null_formula_zi, data = zi_data, dist = "poisson")
            } else if(zi_best_name %in% c("hurdle_nb")) {
              hurdle(null_formula_zi, data = zi_data, dist = "negbin")
            } else if(zi_best_name %in% c("poisson")) {
              glm(as.formula(null_formula_str), data = zi_data, family = poisson)
            } else if(zi_best_name %in% c("negbin")) {
              glm.nb(as.formula(null_formula_str), data = zi_data)
            } else {
              stop("Unknown model type")
            }
            
            ll_full <- as.numeric(logLik(zi_best_model_obj))
            ll_null <- as.numeric(logLik(zi_null))
            
            # McFadden pseudo-R2
            pseudo_r2 <- 1 - (ll_full / ll_null)
            
            # LR test: chi-square statistic and p-value
            lr_stat <- -2 * (ll_null - ll_full)
            df_diff <- attr(logLik(zi_best_model_obj), "df") - 
                        attr(logLik(zi_null), "df")
            lr_pvalue <- pchisq(lr_stat, df = df_diff, lower.tail = FALSE)
            
            list(pseudo_r2 = pseudo_r2, lr_pvalue = lr_pvalue, success = TRUE)
          }, error = function(e) {
            list(success = FALSE)
          })
          
          if(zi_stats$success) {
            rec$recommended_r2 <- zi_stats$pseudo_r2
            rec$recommended_adj_r2 <- NA
            rec$recommended_pvalue <- zi_stats$lr_pvalue
            rec$recommended_aic <- zi_result$best_model$aic
            rec$recommended_model_type <- toupper(zi_result$best_model_name)
            rec$is_zi_model <- TRUE
          } else {
            # If null model fitting fails, keep standard regression stats
            rec$is_zi_model <- FALSE
          }
          
        } else {
          rec$final_model_recommendation <- paste0("Standard ", rec$recommended_model_type)
          rec$final_recommendation_reason <- paste0(
            "Standard regression adequate despite zeros (ΔAIC = ", 
            round(aic_diff, 2), ")")
          rec$is_zi_model <- FALSE
        }
      } else {
        rec$zi_model_available <- FALSE
        rec$final_model_recommendation <- paste0("Standard ", rec$recommended_model_type)
        rec$final_recommendation_reason <- "Zero-inflated model not fitted for this pair"
        rec$is_zi_model <- FALSE
      }
    } else {
      rec$zi_model_available <- FALSE
      rec$final_model_recommendation <- paste0("Standard ", rec$recommended_model_type)
      rec$final_recommendation_reason <- "Zero-inflation not necessary"
      rec$is_zi_model <- FALSE
    }
    
    # STEP 5: OVERALL RECOMMENDATION SUMMARY
    rec$recommendation_summary <- paste0(
      "Use ", rec$final_model_recommendation, 
      " (", rec$include_exclude_outliers, " outliers)")
    
    recommendations[[i]] <- rec
  }
  
  return(recommendations)
}

# Generate recommendations for both species
cat("  Analyzing S.maderensis...\n")
recommendations_SM <- determine_best_approach(
  outlier_analysis_SM$data_with_flags,
  outlier_analysis_SM,
  results_SM_with,
  results_SM_without,
  all_zi_models,
  "SM"
)

cat("  Analyzing S.aurita...\n")
recommendations_SA <- determine_best_approach(
  outlier_analysis_SA$data_with_flags,
  outlier_analysis_SA,
  results_SA_with,
  results_SA_without,
  all_zi_models,
  "SA"
)

cat("  Best approach recommendations complete\n\n")

# -----------------------------------------------------------------
# SECTION 8: VISUALIZATION - RECOMMENDED PLOTS
# -----------------------------------------------------------------

cat("STEP 5: Creating plots based on recommended approaches.. .\n")

create_recommended_plots <- function(species_data_full, outlier_analysis, 
                                     recommendations, species_name, species_color) {
  
  plots <- list()
  
  plot_data_full <- species_data_full %>%
    dplyr::select(Fibers, Fragments, Nematodes, Trematodes, Total_Parasites, 
                  Total_MP, Total_Length, Total_Weight, is_outlier) %>%
    filter(if_all(c(Fibers, Fragments, Nematodes, Trematodes, Total_Parasites, 
                    Total_MP, Total_Length, Total_Weight), 
                  ~ !is.na(.) & is.finite(. )))
  
  # Labels for plot titles (no units)
  title_labels <- list(
    Fibers = "Fibers", Fragments = "Fragments",
    Nematodes = "Nematodes", Trematodes = "Trematodes",
    Total_Parasites = "Total Parasites", Total_MP = "Total Microplastics",
    Total_Length = "Total Length", Total_Weight = "Total Weight"
  )
  
  # Labels for axis titles (with units)
  axis_labels <- list(
    Fibers = "Fibers", Fragments = "Fragments",
    Nematodes = "Nematodes", Trematodes = "Trematodes",
    Total_Parasites = "Total Parasites", Total_MP = "Total Microplastics",
    Total_Length = "Total Length (cm)", Total_Weight = "Total Weight (g)"
  )
  
  panel_labels <- LETTERS[1:11]
  
  for(i in 1:11) {
    rec <- recommendations[[i]]
    
    x_var <- rec$x_variable
    y_var <- rec$y_variable
    
    x_outlier_indices <- outlier_analysis$outlier_summary[[x_var]]$outlier_indices
    y_outlier_indices <- outlier_analysis$outlier_summary[[y_var]]$outlier_indices
    
    pair_outlier_indices <- unique(c(x_outlier_indices, y_outlier_indices))
    
    plot_data_full$is_pair_outlier <- FALSE
    if(length(pair_outlier_indices) > 0) {
      for(idx in pair_outlier_indices) {
        if(idx <= nrow(plot_data_full)) {
          plot_data_full$is_pair_outlier[idx] <- TRUE
        }
      }
    }
    
    n_pair_outliers <- sum(plot_data_full$is_pair_outlier)
    
    exclude_outliers_from_fit <- (rec$include_exclude_outliers == "EXCLUDE")
    
    if(exclude_outliers_from_fit && n_pair_outliers > 0) {
      fit_data <- plot_data_full %>% filter(!is_pair_outlier)
    } else {
      fit_data <- plot_data_full
    }
    
    x_axis_info <- get_axis_limits(plot_data_full[[x_var]])
    
    p <- ggplot(plot_data_full, aes(x = .data[[x_var]], y = .data[[y_var]])) +
      geom_point(data = plot_data_full %>% filter(! is_pair_outlier), 
                 size = 1, alpha = 0.6, color = "#2C3E50") +
      geom_point(data = plot_data_full %>% filter(is_pair_outlier), 
                 size = 1, alpha = 1, color = "#E74C3C")
    
    use_zi_model <- grepl("ZIP|ZINB|HURDLE", toupper(rec$final_model_recommendation))
    model_label <- rec$recommended_model_type
    
    if(use_zi_model && !is.null(rec$zi_model_available) && rec$zi_model_available) {
      p <- p + geom_smooth(data = fit_data,
                           method = "glm", 
                           method.args = list(family = poisson),
                           se = TRUE, 
                           color = species_color,
                           fill = species_color,
                           alpha = 0.2)
      
      model_label <- rec$final_model_recommendation
      
    } else {
      x_vals <- fit_data[[x_var]]
      y_vals <- fit_data[[y_var]]
      
      valid_data <- ! is.na(x_vals) & !is.na(y_vals) & 
        is.finite(x_vals) & is.finite(y_vals)
      x_vals <- x_vals[valid_data]
      y_vals <- y_vals[valid_data]
      
      model_type <- rec$recommended_model_type
      model_formula <- y ~ x
      
      if(length(x_vals) >= 3) {
        if(model_type == "Linear") {
          model_formula <- y ~ x
          
        } else if(model_type == "Quadratic") {
          model_formula <- y ~ x + I(x^2)
          
        } else if(model_type == "Logarithmic" && all(x_vals > 0)) {
          model_formula <- y ~ log(x)
          
        } else if(model_type == "Exponential" && all(y_vals > 0)) {
          model_formula <- y ~ x
          
        } else if(model_type == "Power" && all(x_vals > 0) && all(y_vals > 0)) {
          tryCatch({
            power_fit <- lm(log(y_vals) ~ log(x_vals))
            a <- exp(coef(power_fit)[1])
            b <- coef(power_fit)[2]
            
            power_pred <- function(x) a * x^b
            
            x_range_pred <- seq(min(x_vals, na.rm = TRUE), 
                                max(x_vals, na.rm = TRUE), 
                                length.out = 100)
            pred_data <- data.frame(
              x = x_range_pred,
              y = power_pred(x_range_pred)
            )
            
            p <- p + geom_line(data = pred_data, 
                               aes(x = x, y = y),
                               color = species_color, 
                               linewidth = 1)
            
            model_label <- "Power"
            model_formula <- NULL
            
          }, error = function(e) {
            model_formula <<- y ~ x
          })
        }
        
        if(!is.null(model_formula)) {
          p <- p + geom_smooth(data = fit_data,
                               method = "lm", 
                               formula = model_formula,
                               se = TRUE, 
                               color = species_color,
                               fill = species_color,
                               alpha = 0.2)
        }
      }
    }
    
    title_text <- paste0(title_labels[[x_var]], " vs ", title_labels[[y_var]])
    
    # MODIFIED: X-axis handling for fragments relationships
    if(x_var == "Fragments" && y_var %in% c("Nematodes", "Trematodes", "Total_Parasites")) {
      x_max <- max(plot_data_full[[x_var]], na.rm = TRUE)
      # For SA (0-1), show only 0 and 1; for SM (0-6) show regular ticks
      if(x_max <= 1) {
        p <- p + scale_x_continuous(limits = c(-0.025, 1.025), 
                                    breaks = c(0, 1),
                                    labels = c("0", "1"),
                                    expand = c(0, 0))
      } else {
        p <- p + scale_x_continuous(limits = c(-0.1, 6.1), 
                                    expand = c(0, 0),
                                    labels = function(x) as.integer(x))
      }
    } else if(x_axis_info$use_special) {
      p <- p + scale_x_continuous(limits = x_axis_info$limits,
                                  breaks = x_axis_info$breaks,
                                  labels = as.character(x_axis_info$breaks),
                                  expand = c(0, 0))
    } else {
      p <- p + scale_x_continuous(labels = function(x) as.integer(x))
    }
    
    p <- p + scale_y_continuous(labels = function(x) as.integer(x))
    
    p_text <- ifelse(is.na(rec$recommended_pvalue), "NA", 
                     ifelse(rec$recommended_pvalue < 0.001, "≤ 0.001", 
                            sprintf("= %.3f", rec$recommended_pvalue)))
    
    if(n_pair_outliers == 0) {
      outlier_text <- "No outliers"
    } else if(exclude_outliers_from_fit) {
      outlier_text <- sprintf("Outliers excluded (n=%d)", n_pair_outliers)
    } else if(grepl("minimal", rec$include_exclude_outliers, ignore.case = TRUE)) {
      outlier_text <- sprintf("Outliers kept (n=%d, minimal impact)", n_pair_outliers)
    } else {
      outlier_text <- sprintf("Outliers included (n=%d)", n_pair_outliers)
    }
    
    # Use Pseudo-R2 label for ZI models, Adj R2 for standard models
    if(!is.null(rec$is_zi_model) && rec$is_zi_model) {
      r2_label <- paste0("Pseudo-R²= ", sprintf("%.3f", rec$recommended_r2))
    } else {
      r2_label <- paste0("Adj R²= ", sprintf("%.3f", rec$recommended_adj_r2))
    }
    
    # MODIFIED: Two-line subtitle with outlier info first
    subtitle_text <- paste0(
      outlier_text, " | ", model_label, "\n",
      r2_label, " | p", p_text
    )
    
    p <- p + 
      labs(title = title_text,
           subtitle = subtitle_text,
           x = axis_labels[[x_var]], 
           y = axis_labels[[y_var]]) +
      theme_minimal() +
      theme(plot.title = element_text(size = 7, face = "bold", hjust = 0.5, 
                                      margin = margin(b = 2)),
            plot.subtitle = element_text(size = 6, hjust = 0.5, 
                                         margin = margin(b = 5)),
            axis.title.x = element_text(size = 6),
            axis.title.y = element_text(size = 6),
            axis.text = element_text(size = 5),
            panel.grid.major = element_line(linetype = "dotted", color = "gray70"),
            panel.grid.minor = element_line(linetype = "dotted", color = "gray85"),
            plot.margin = margin(5, 10, 5, 5))
    
    # Use annotation_custom with grob for absolute positioning
    # This ensures the label stays in the top-right corner regardless of data
    label_grob <- grid::textGrob(
      label = panel_labels[i],
      x = 0.95,  # 95% from left (near right edge)
      y = 0.95,  # 95% from bottom (near top edge)
      just = c("right", "top"),
      gp = grid::gpar(fontsize = 7, fontface = "bold", col = "black")
    )
    
    p <- p + annotation_custom(
      grob = label_grob,
      xmin = -Inf, xmax = Inf,
      ymin = -Inf, ymax = Inf
    )
    
    plots[[i]] <- p
  }
  
  return(plots)
}

cat("  Creating recommended plots for S. maderensis.. .\n")
plots_SM_recommended <- create_recommended_plots(
  outlier_analysis_SM$data_with_flags,
  outlier_analysis_SM,
  recommendations_SM,
  "SM",
  "#E74C3C"
)

cat("  Creating recommended plots for S. aurita.. .\n")
plots_SA_recommended <- create_recommended_plots(
  outlier_analysis_SA$data_with_flags,
  outlier_analysis_SA,
  recommendations_SA,
  "SA",
  "#3498DB"
)

width_centimeters <- 15.5  # MODIFIED: Exactly 15.5 cm for journal specifications
height_centimeters_3rows <- 24.61 * 3 / 4  # Reduced height for 3 rows instead of 4

cat("  Saving recommended approach plots (panels A-I only)...\n")

# SM: panels A-I (first 9 plots) in a 3x3 grid
tiff(file.path(out4, "microplastic_parasite_SM_recommended_approach.tiff"), 
     width = width_centimeters, height = height_centimeters_3rows, units = "cm", 
     res = 300, compression = "lzw")
grid.arrange(grobs = plots_SM_recommended[1:9], ncol = 3, nrow = 3,
             top = textGrob(bquote(bolditalic("Sardinella maderensis")~bold("(R. T. Lowe, 1838)")),
                            gp = gpar(fontsize = 12)))
dev.off()

# SA: panels A-I (first 9 plots) in a 3x3 grid
tiff(file.path(out4, "microplastic_parasite_SA_recommended_approach.tiff"), 
     width = width_centimeters, height = height_centimeters_3rows, units = "cm", 
     res = 300, compression = "lzw")
grid.arrange(grobs = plots_SA_recommended[1:9], ncol = 3, nrow = 3,
             top = textGrob(bquote(bolditalic("Sardinella aurita")~bold("Valenciennes, 1847")),
                            gp = gpar(fontsize = 12)))
dev.off()

cat("  Recommended approach plots created successfully\n\n")

# -----------------------------------------------------------------
# NEW COMBINED IMAGE: Length/Weight vs Total Parasites for both species
# -----------------------------------------------------------------

cat("  Creating combined length/weight vs parasites plot...\n")

# Helper function to relabel a panel letter in a plot
relabel_panel <- function(plot_obj, new_label) {
  # Rebuild the annotation_custom layer with the new label
  label_grob <- grid::textGrob(
    label = new_label,
    x = 0.95,
    y = 0.95,
    just = c("right", "top"),
    gp = grid::gpar(fontsize = 7, fontface = "bold", col = "black")
  )
  # Remove the old annotation_custom layer (last layer) and add the new one
  n_layers <- length(plot_obj$layers)
  plot_obj$layers[[n_layers]] <- NULL
  plot_obj + annotation_custom(
    grob = label_grob,
    xmin = -Inf, xmax = Inf,
    ymin = -Inf, ymax = Inf
  )
}

# Shared y-axis limits and breaks for all 4 panels (every 20 units)
shared_y_limits <- c(0, 65)
shared_y_breaks <- seq(0, 60, by = 20)

# Shared x-axis limits for Length panels (A & C) and Weight panels (B & D)
shared_x_limits_length <- c(17, 36)
shared_x_limits_weight <- c(40, 400)

# Helper to apply shared y-axis and optionally remove y-axis label/title
apply_shared_y <- function(plot_obj, remove_y_label = FALSE) {
  plot_obj <- plot_obj +
    scale_y_continuous(limits = shared_y_limits,
                       breaks = shared_y_breaks,
                       labels = as.character(shared_y_breaks))
  if (remove_y_label) {
    plot_obj <- plot_obj +
      theme(axis.title.y = element_blank(),
            axis.text.y = element_blank())
  }
  plot_obj
}

# Helper to apply shared x-axis for Length or Weight
apply_shared_x <- function(plot_obj, x_limits) {
  plot_obj + scale_x_continuous(limits = x_limits)
}

# Relabel: SA panels J->A, K->B; SM panels J->C, K->D
# Apply shared y-axis AND shared x-axis
panel_A <- relabel_panel(plots_SA_recommended[[10]], "A") |> 
  apply_shared_y(remove_y_label = FALSE) |> 
  apply_shared_x(shared_x_limits_length)

panel_B <- relabel_panel(plots_SA_recommended[[11]], "B") |> 
  apply_shared_y(remove_y_label = TRUE) |> 
  apply_shared_x(shared_x_limits_weight)

panel_C <- relabel_panel(plots_SM_recommended[[10]], "C") |> 
  apply_shared_y(remove_y_label = FALSE) |> 
  apply_shared_x(shared_x_limits_length)

panel_D <- relabel_panel(plots_SM_recommended[[11]], "D") |> 
  apply_shared_y(remove_y_label = TRUE) |> 
  apply_shared_x(shared_x_limits_weight)

# Species title grobs
title_SA <- textGrob(bquote(bolditalic("Sardinella aurita")~bold("Valenciennes, 1847")),
                     gp = gpar(fontsize = 12),
                     y = unit(0, "npc"),
                     just = "bottom")
title_SM <- textGrob(bquote(bolditalic("Sardinella maderensis")~bold("(R. T. Lowe, 1838)")),
                     gp = gpar(fontsize = 12),
                     y = unit(0, "npc"),
                     just = "bottom")

# Combine: title_SA, row of A & B, title_SM, row of C & D
combined_width <- 15.93 * 2 / 3   # 2 columns instead of 3
combined_height <- 24.61 * 2 / 4 + 2.5  # 2 plot rows + space for 2 title rows

tiff(file.path(out4, "length_weight_parasites_combined.tiff"), 
     width = combined_width, height = combined_height, units = "cm", 
     res = 300, compression = "lzw")

grid.arrange(
  title_SA,
  arrangeGrob(panel_A, panel_B, ncol = 2),
  title_SM,
  arrangeGrob(panel_C, panel_D, ncol = 2),
  ncol = 1,
  heights = c(0.8, 5, 0.8, 5)
)

dev.off()

cat("  Combined length/weight vs parasites plot created successfully\n\n")

# -----------------------------------------------------------------
# SECTION 9: VISUALIZATION - STANDARD PLOTS (WITH/WITHOUT OUTLIERS)
# -----------------------------------------------------------------

cat("STEP 6: Creating standard comparison plots (WITH/WITHOUT outliers)...\n")

# Function to create standard plots with subtitle annotations
create_plots <- function(full_data_with_flags, results, species_name, species_color, 
                         include_outliers_in_model, data_type) {
  
  plot_data <- full_data_with_flags %>%
    dplyr::select(Fibers, Fragments, Nematodes, Trematodes, Total_Parasites, 
                  Total_MP, Total_Length, Total_Weight, is_outlier) %>%
    filter(!  is.na(Fibers) & ! is.na(Fragments) & !is.na(Nematodes) & 
             !is.na(Trematodes) & !is.na(Total_Parasites) & !is.na(Total_MP) & 
             !is.na(Total_Length) & !is.na(Total_Weight) &
             is.finite(Fibers) & is.finite(Fragments) & is.finite(Nematodes) & 
             is.finite(Trematodes) & is.finite(Total_Parasites) & is.finite(Total_MP) & 
             is.finite(Total_Length) & is.finite(Total_Weight))
  
  plots <- list()
  
  var_pairs <- list(
    list(x = "Fibers", y = "Nematodes", idx = 1),
    list(x = "Fibers", y = "Trematodes", idx = 2),
    list(x = "Fibers", y = "Total_Parasites", idx = 3),
    list(x = "Fragments", y = "Nematodes", idx = 4),
    list(x = "Fragments", y = "Trematodes", idx = 5),
    list(x = "Fragments", y = "Total_Parasites", idx = 6),
    list(x = "Total_MP", y = "Nematodes", idx = 7),
    list(x = "Total_MP", y = "Trematodes", idx = 8),
    list(x = "Total_MP", y = "Total_Parasites", idx = 9),
    list(x = "Total_Length", y = "Total_Parasites", idx = 10),
    list(x = "Total_Weight", y = "Total_Parasites", idx = 11)
    # Note: Pair 12 (Total_Length vs Total_Weight) excluded - plotted separately
  )
  
  axis_labels <- list(
    Fibers = "Fibers", Fragments = "Fragments",
    Nematodes = "Nematodes", Trematodes = "Trematodes",
    Total_Parasites = "Total Parasites", Total_MP = "Total Microplastics",
    Total_Length = "Total Length (cm)", Total_Weight = "Total Weight (g)"
  )
  
  for(i in 1:11) {  # Changed from 1:12 to 1:11
    pair <- var_pairs[[i]]
    result <- results[[pair$idx]]
    
    x_axis_info <- get_axis_limits(plot_data[[pair$x]])
    
    p <- ggplot(plot_data, aes(x = .data[[pair$x]], y = .data[[pair$y]])) +
      geom_point(data = plot_data %>% filter(!  is_outlier), 
                 size = 1, alpha = 0.6, color = "#2C3E50") +
      geom_point(data = plot_data %>% filter(is_outlier), 
                 size = 1, alpha = 1, color = "#E74C3C")
    
    if(!   is.null(result$best_model_object)) {
      if(include_outliers_in_model) {
        p <- p + geom_smooth(data = plot_data,
                             method = "lm", 
                             formula = formula(result$best_model_object),
                             se = TRUE, color = species_color, 
                             fill = species_color, alpha = 0.2)
      } else {
        p <- p + geom_smooth(data = plot_data %>% filter(!  is_outlier),
                             method = "lm", 
                             formula = formula(result$best_model_object),
                             se = TRUE, color = species_color, 
                             fill = species_color, alpha = 0.2)
      }
    }
    
    title_text <- paste0(axis_labels[[pair$x]], " vs ", axis_labels[[pair$y]])
    p <- p + labs(title = title_text, 
                  x = axis_labels[[pair$x]], 
                  y = axis_labels[[pair$y]])
    
    # MODIFIED: X-axis handling for fragments relationships
    if(pair$x == "Fragments" && pair$y %in% c("Nematodes", "Trematodes", "Total_Parasites")) {
      x_max <- max(plot_data[[pair$x]], na.rm = TRUE)
      # For SA (0-1), show only 0 and 1; for SM (0-6) show regular ticks
      if(x_max <= 1) {
        p <- p + scale_x_continuous(limits = c(-0.025, 1.025), 
                                    breaks = c(0, 1),
                                    labels = c("0", "1"),
                                    expand = c(0, 0))
      } else {
        p <- p + scale_x_continuous(limits = c(-0.1, 6.1), 
                                    expand = c(0, 0),
                                    labels = function(x) as.integer(x))
      }
    } else if(x_axis_info$use_special) {
      p <- p + scale_x_continuous(limits = x_axis_info$limits,
                                  breaks = x_axis_info$breaks,
                                  labels = as.character(x_axis_info$breaks),
                                  expand = c(0, 0))
    } else {
      p <- p + scale_x_continuous(labels = function(x) as.integer(x))
    }
    
    p <- p + scale_y_continuous(labels = function(x) as.integer(x))
    
    p <- p + theme_minimal() +
      theme(plot.title = element_text(size = 7, face = "bold", hjust = 0.5, 
                                      margin = margin(b = 2)),
            plot.subtitle = element_text(size = 6, hjust = 0.5, 
                                         margin = margin(b = 5)),
            axis.title.x = element_text(size = 6),
            axis.title.y = element_text(size = 6),
            axis.text = element_text(size = 5),
            panel.grid.major = element_line(linetype = "dotted", color = "gray70"),
            panel.grid.minor = element_line(linetype = "dotted", color = "gray85"))
    
    # Create subtitle text with corrected p-value format
    p_text <- ifelse(is.na(result$p_value), "NA", 
                     ifelse(result$p_value < 0.001, "≤ 0.001", 
                            sprintf("= %.3f", result$p_value)))
    
    outlier_status <- ifelse(include_outliers_in_model, 
                             "Outliers included", 
                             "Outliers excluded")
    
    # MODIFIED: Two-line subtitle with outlier info first
    subtitle_text <- paste0(
      outlier_status, " | ", result$best_model, "\n",
      "Adj R²= ", sprintf("%.3f", result$adj_r_squared), " | p", p_text
    )
    
    p <- p + labs(subtitle = subtitle_text)
    
    plots[[i]] <- p
  }
  
  return(plots)
}

# Create all four sets of plots
plots_SM_with <- create_plots(outlier_analysis_SM$data_with_flags, 
                              results_SM_with, "SM", "#E74C3C", 
                              include_outliers_in_model = TRUE, "WITH")

plots_SM_without <- create_plots(outlier_analysis_SM$data_with_flags, 
                                 results_SM_without, "SM", "#E74C3C", 
                                 include_outliers_in_model = FALSE, "WITHOUT")

plots_SA_with <- create_plots(outlier_analysis_SA$data_with_flags, 
                              results_SA_with, "SA", "#3498DB", 
                              include_outliers_in_model = TRUE, "WITH")

plots_SA_without <- create_plots(outlier_analysis_SA$data_with_flags, 
                                 results_SA_without, "SA", "#3498DB", 
                                 include_outliers_in_model = FALSE, "WITHOUT")

# Save all four plot sets
tiff(file.path(out4, "microplastic_parasite_SM_with_outliers.tiff"), 
     width = 15.5, height = 24.61, units = "cm", 
     res = 300, compression = "lzw")
grid.arrange(grobs = plots_SM_with, ncol = 3, nrow = 4,
             top = textGrob(expression(paste(italic("Sardinella maderensis"), 
                                             " - analysis with outliers")),
                            gp = gpar(fontsize = 12)))
dev.off()

tiff(file.path(out4, "microplastic_parasite_SM_without_outliers.tiff"), 
     width = 15.5, height = 24.61, units = "cm", 
     res = 300, compression = "lzw")
grid.arrange(grobs = plots_SM_without, ncol = 3, nrow = 4,
             top = textGrob(expression(paste(italic("Sardinella maderensis"), 
                                             " - analysis without outliers")),
                            gp = gpar(fontsize = 12)))
dev.off()

tiff(file.path(out4, "microplastic_parasite_SA_with_outliers.tiff"), 
     width = 15.5, height = 24.61, units = "cm", 
     res = 300, compression = "lzw")
grid.arrange(grobs = plots_SA_with, ncol = 3, nrow = 4,
             top = textGrob(expression(paste(italic("Sardinella aurita"), 
                                             " - analysis with outliers")),
                            gp = gpar(fontsize = 12)))
dev.off()

tiff(file.path(out4, "microplastic_parasite_SA_without_outliers.tiff"), 
     width = 15.5, height = 24.61, units = "cm", 
     res = 300, compression = "lzw")
grid.arrange(grobs = plots_SA_without, ncol = 3, nrow = 4,
             top = textGrob(expression(paste(italic("Sardinella aurita"), 
                                             " - analysis without outliers")),
                            gp = gpar(fontsize = 12)))
dev.off()

cat("  Standard comparison plots created\n\n")

# -----------------------------------------------------------------
# SECTION 10: VISUALIZATION - ZERO-INFLATED MODEL PLOTS
# -----------------------------------------------------------------

cat("STEP 7: Creating zero-inflated model plots...\n")

# Function to create zero-inflated model plots
create_zi_plots <- function(all_models, species_name, species_color, filename) {
  
  species_full <- if(species_name == "SM") "Sardinella maderensis" else "Sardinella aurita"
  
  species_models <- all_models[grepl(paste0("^", species_name, "_"), names(all_models))]
  
  plots <- list()
  plot_idx <- 1
  
  for(model_name in names(species_models)) {
    m <- species_models[[model_name]]
    
    species_data <- if(species_name == "SM") data_SM else data_SA
    clean_data <- species_data[!  is.na(species_data[[m$outcome]]) & 
                                 ! is.na(species_data[[m$predictor]]), ]
    
    # Create proper axis labels
    axis_labels <- list(
      Fibers = "Fibers",
      Fragments = "Fragments",
      Nematodes = "Nematodes",
      Trematodes = "Trematodes",
      Total_Parasites = "Total Parasites",
      Total_MP = "Total Microplastics",
      Total_Length = "Total Length",
      Total_Weight = "Total Weight"
    )
    
    x_label <- ifelse(m$predictor %in% names(axis_labels), 
                      axis_labels[[m$predictor]], 
                      m$predictor)
    y_label <- ifelse(m$outcome %in% names(axis_labels), 
                      axis_labels[[m$outcome]], 
                      m$outcome)
    
    
    p <- ggplot(clean_data, aes(x = .data[[m$predictor]], y = .data[[m$outcome]])) +
      geom_point(alpha = 0.5, size = 1.5, color = species_color) +
      geom_smooth(method = "glm", 
                  method.args = list(family = poisson),
                  se = TRUE, 
                  color = species_color,
                  fill = species_color,
                  alpha = 0.2) +
      labs(title = paste0(y_label, " vs ", x_label),
           subtitle = paste0("Best model: ", toupper(m$best_model_name), 
                             " | Zeros: ", m$n_zeros, " (", 
                             round(m$prop_zeros*100, 1), "%)"),
           x = x_label,
           y = y_label) +
      theme_minimal() +
      theme(plot.title = element_text(size = 10, face = "bold"),
            plot.subtitle = element_text(size = 8),
            axis.title = element_text(size = 8),
            panel.grid.major = element_line(linetype = "dotted"))
    
    plots[[plot_idx]] <- p
    plot_idx <- plot_idx + 1
  }
  
  tiff(filename, width = 20.3, height = 25.4, units = "cm", res = 300, compression = "lzw")
  
  # Create title with species name
  title_expr <- if(species_name == "SM") {
    expression(paste(italic("Sardinella maderensis"), " - Zero-Inflated Model Analysis"))
  } else {
    expression(paste(italic("Sardinella aurita"), " - Zero-Inflated Model Analysis"))
  }
  
  grid.arrange(grobs = plots, ncol = 2,
               top = textGrob(title_expr,
                              gp = gpar(fontsize = 14, fontface = "bold")))
  
  dev.off()
}

create_zi_plots(all_zi_models, "SM", "#E74C3C", file.path(out4, "zero_inflated_plots_SM.tiff"))
create_zi_plots(all_zi_models, "SA", "#3498DB", file.path(out4, "zero_inflated_plots_SA.tiff"))

cat("  Zero-inflated model plots created\n\n")

# -----------------------------------------------------------------
# SECTION 11:  VISUALIZATION - LENGTH-WEIGHT RELATIONSHIP PLOTS
# -----------------------------------------------------------------

cat("STEP 7B:  Creating combined length-weight relationship plots.. .\n")

# Function to create length-weight plot with confidence bands
create_length_weight_plot <- function(species_data_full, outlier_analysis, 
                                      recommendations, species_name, species_color,
                                      x_limits = NULL, y_limits = NULL) {
  
  # Get the length-weight relationship (pair #12)
  rec <- recommendations[[12]]
  
  # Prepare data
  plot_data_full <- species_data_full %>%
    dplyr::select(Total_Length, Total_Weight, is_outlier) %>%
    filter(!is.na(Total_Length) & !is.na(Total_Weight) &
             is.finite(Total_Length) & is.finite(Total_Weight))
  
  x_var <- "Total_Length"
  y_var <- "Total_Weight"
  
  # Identify outliers specific to this pair
  x_outlier_indices <- outlier_analysis$outlier_summary[[x_var]]$outlier_indices
  y_outlier_indices <- outlier_analysis$outlier_summary[[y_var]]$outlier_indices
  pair_outlier_indices <- unique(c(x_outlier_indices, y_outlier_indices))
  
  plot_data_full$is_pair_outlier <- FALSE
  if(length(pair_outlier_indices) > 0) {
    for(idx in pair_outlier_indices) {
      if(idx <= nrow(plot_data_full)) {
        plot_data_full$is_pair_outlier[idx] <- TRUE
      }
    }
  }
  
  n_pair_outliers <- sum(plot_data_full$is_pair_outlier)
  
  # Determine if excluding outliers
  exclude_outliers_from_fit <- (rec$include_exclude_outliers == "EXCLUDE")
  
  if(exclude_outliers_from_fit && n_pair_outliers > 0) {
    fit_data <- plot_data_full %>% filter(! is_pair_outlier)
  } else {
    fit_data <- plot_data_full
  }
  
  # Create base plot
  p <- ggplot(plot_data_full, aes(x = Total_Length, y = Total_Weight)) +
    geom_point(data = plot_data_full %>% filter(! is_pair_outlier), 
               size = 2.5, alpha = 0.6, color = "#2C3E50") +
    geom_point(data = plot_data_full %>% filter(is_pair_outlier), 
               size = 2.5, alpha = 1, color = "#E74C3C")
  
  # Add model fit with confidence bands
  use_zi_model <- grepl("ZIP|ZINB|HURDLE", toupper(rec$final_model_recommendation))
  
  if(!use_zi_model) {
    x_vals <- fit_data[[x_var]]
    y_vals <- fit_data[[y_var]]
    
    valid_data <- ! is.na(x_vals) & !is.na(y_vals) & 
      is.finite(x_vals) & is.finite(y_vals)
    x_vals <- x_vals[valid_data]
    y_vals <- y_vals[valid_data]
    
    if(length(x_vals) >= 3) {
      model_type <- rec$recommended_model_type
      
      if(model_type == "Power" && all(x_vals > 0) && all(y_vals > 0)) {
        # Power model with confidence bands
        tryCatch({
          power_fit <- lm(log(y_vals) ~ log(x_vals))
          a <- exp(coef(power_fit)[1])
          b <- coef(power_fit)[2]
          
          # Get residual standard error for confidence bands
          sigma <- summary(power_fit)$sigma
          
          # Create prediction data
          x_range <- seq(min(x_vals, na.rm = TRUE), 
                         max(x_vals, na.rm = TRUE), 
                         length.out = 200)
          
          # Predict on log scale
          log_x_range <- log(x_range)
          
          # Back-transform to original scale
          pred_data <- data.frame(
            x = x_range,
            y = exp(coef(power_fit)[1] + coef(power_fit)[2] * log_x_range),
            ymin = exp(coef(power_fit)[1] + coef(power_fit)[2] * log_x_range - 1.96 * sigma),
            ymax = exp(coef(power_fit)[1] + coef(power_fit)[2] * log_x_range + 1.96 * sigma)
          )
          
          # Add confidence ribbon
          p <- p + geom_ribbon(data = pred_data,
                               aes(x = x, ymin = ymin, ymax = ymax),
                               fill = species_color,
                               alpha = 0.2,
                               inherit.aes = FALSE)
          
          # Add fitted line
          p <- p + geom_line(data = pred_data, 
                             aes(x = x, y = y),
                             color = species_color, 
                             linewidth = 1.2,
                             inherit.aes = FALSE)
          
        }, error = function(e) {
          # Fallback to geom_smooth if power model fails
          p <<- p + geom_smooth(data = fit_data,
                                method = "lm", 
                                formula = y ~ x,
                                se = TRUE, 
                                color = species_color,
                                fill = species_color,
                                alpha = 0.2,
                                linewidth = 1.2)
        })
      } else {
        # Other model types with geom_smooth (has built-in confidence bands)
        if(model_type == "Quadratic") {
          model_formula <- y ~ x + I(x^2)
        } else if(model_type == "Logarithmic" && all(x_vals > 0)) {
          model_formula <- y ~ log(x)
        } else {
          model_formula <- y ~ x
        }
        
        p <- p + geom_smooth(data = fit_data,
                             method = "lm", 
                             formula = model_formula,
                             se = TRUE,  # Show confidence bands
                             color = species_color,
                             fill = species_color,
                             alpha = 0.2,
                             linewidth = 1.2)
      }
    }
  }
  
  # Get species name with authority
  species_title <- ifelse(species_name == "SM",
                         expression(bolditalic("Sardinella maderensis")~bold("(R. T. Lowe, 1838)")),
                         expression(bolditalic("Sardinella aurita")~bold("Valenciennes, 1847")))
  
  # Create p_text
  p_text <- ifelse(is.na(rec$recommended_pvalue), "NA", 
                   ifelse(rec$recommended_pvalue < 0.001, "≤ 0.001", 
                          sprintf("= %.3f", rec$recommended_pvalue)))
  
  # Calculate total sample size
  n_total <- nrow(plot_data_full)
  
  # Create outlier_text
  if(n_pair_outliers == 0) {
    outlier_text <- "No outliers"
  } else if(exclude_outliers_from_fit) {
    outlier_text <- sprintf("Outliers excluded (n=%d)", n_pair_outliers)
  } else if(rec$include_exclude_outliers == "EITHER (minimal difference)") {
    outlier_text <- sprintf("Outliers kept (n=%d, minimal impact)", n_pair_outliers)
  } else {
    outlier_text <- sprintf("Outliers included (n=%d)", n_pair_outliers)
  }
  
  # Create subtitle WITHOUT species name (only stats)
  subtitle_text <- paste0(
    outlier_text, " | ",
    rec$recommended_model_type, " | ",
    "Adj R²= ", sprintf("%.3f", rec$recommended_adj_r2), " | ",
    "p", p_text, " | ",
    "n= ", n_total
  )
  
  # Add labels with species name as TITLE and apply axis limits
  p <- p + labs(title = species_title,
                subtitle = subtitle_text,
                x = "Total Length (cm)", 
                y = "Total Weight (g)") +
    scale_x_continuous(limits = x_limits,
                       labels = function(x) as.integer(x),
                       expand = expansion(mult = c(0.25, 0.25)),
                       oob = scales::oob_keep) +
    scale_y_continuous(limits = y_limits,
                       labels = function(x) format(x, scientific = FALSE),
                       expand = expansion(mult = c(0.02, 0.02)),
                       oob = scales:: oob_keep) +
        theme_minimal() +
    theme(
      # Plot title (species name with authority) - centered on full image width
      plot.title = element_text(size = 11, hjust = 0.5, 
                                margin = margin(b = 3)),
      plot.title.position = "plot",  # Centers across full plot width
      
      # Subtitle (model info + stats)
      plot.subtitle = element_text(size = 8, hjust = 0.5, 
                                   margin = margin(b = 10)),
      
      # Axis titles
      axis.title.x = element_text(size = 11, margin = margin(t = 8), face = "bold"),
      axis.title.y = element_text(size = 11, margin = margin(r = 8), face = "bold"),
      
      # Axis tick labels
      axis.text.x = element_text(size = 9),
      axis.text.y = element_text(size = 9),
      
      # Grid lines
      panel.grid.major = element_line(linetype = "dotted", color = "gray70", linewidth = 0.5),
      panel.grid.minor = element_line(linetype = "dotted", color = "gray85", linewidth = 0.3),
      
      # Panel border
      panel.border = element_rect(color = "gray50", fill = NA, linewidth = 0.5))
  
  return(p)
}

# Calculate global axis limits for both species
data_SM_clean <- outlier_analysis_SM$data_with_flags %>%
  filter(!is.na(Total_Length) & !is.na(Total_Weight) &
           is.finite(Total_Length) & is.finite(Total_Weight))

data_SA_clean <- outlier_analysis_SA$data_with_flags %>%
  filter(!is.na(Total_Length) & !is.na(Total_Weight) &
           is.finite(Total_Length) & is.finite(Total_Weight))

# Get global min/max for x-axis (Total_Length)
global_x_min <- min(c(data_SM_clean$Total_Length, data_SA_clean$Total_Length), na.rm = TRUE)
global_x_max <- max(c(data_SM_clean$Total_Length, data_SA_clean$Total_Length), na.rm = TRUE)

# Get global min/max for y-axis (Total_Weight)
global_y_min <- min(c(data_SM_clean$Total_Weight, data_SA_clean$Total_Weight), na.rm = TRUE)
global_y_max <- max(c(data_SM_clean$Total_Weight, data_SA_clean$Total_Weight), na.rm = TRUE)

# Add some padding (5% on each side)
x_range <- global_x_max - global_x_min
y_range <- global_y_max - global_y_min

x_limits <- c(global_x_min - 0 * x_range, global_x_max + 0 * x_range)
y_limits <- c(global_y_min - 0.25 * y_range, global_y_max + 0.25 * y_range)

cat(sprintf("  Shared axis limits: X [%.1f, %.1f], Y [%.1f, %.1f]\n", 
            x_limits[1], x_limits[2], y_limits[1], y_limits[2]))

# Create length-weight plots with shared axis limits
plot_LW_SM <- create_length_weight_plot(
  outlier_analysis_SM$data_with_flags,
  outlier_analysis_SM,
  recommendations_SM,
  "SM",
  "#E74C3C",  # Pastel red for S. maderensis
  x_limits = x_limits,
  y_limits = y_limits
)

plot_LW_SA <- create_length_weight_plot(
  outlier_analysis_SA$data_with_flags,
  outlier_analysis_SA,
  recommendations_SA,
  "SA",
  "#3498DB",  # Blue for S. aurita
  x_limits = x_limits,
  y_limits = y_limits
)

# Save with spacer between plots
tiff(file.path(out4, "length_weight_both_species_recommended.tiff"), 
     width = 8, height = 12, units = "cm", 
     res = 300, compression = "lzw")
grid.arrange(plot_LW_SM, 
             rectGrob(gp = gpar(col = "white", fill = "white")),  # White spacer
             plot_LW_SA, 
             ncol = 1, 
             nrow = 3,
             heights = c(1, 0.05, 1))
dev.off()

cat("  Length-weight relationship plots created\n\n")

# -----------------------------------------------------------------
# SECTION 12: TEXT REPORTS - OUTLIER ANALYSIS
# -----------------------------------------------------------------

cat("STEP 8: Writing outlier analysis reports...\n")

# Function to write outlier analysis report
write_outlier_report <- function(outlier_analysis, species_name, filename) {
  sink(filename)
  cat("=================================================================\n")
  cat("OUTLIER DETECTION AND ZERO-INFLATION ANALYSIS\n")
  cat("=================================================================\n\n")
  cat("Date: 2026-01-16\n")
  cat("Analyst: Pedro-Morais-76\n\n")
  cat(paste0("Species: ", species_name, "\n"))
  cat("Data file: MP_Parasites_SM_SA_2026.xlsx\n\n")
  cat("=================================================================\n\n")
  
  cat("METHODOLOGY\n")
  cat("-----------------------------------------------------------------\n")
  cat("Outlier Detection Methods:\n\n")
  cat("1.IQR Method (Interquartile Range):\n")
  cat("   Tukey, J.W.(1977).Exploratory Data Analysis.Addison-Wesley.\n")
  cat("   - Outliers: values < Q1 - 1.5*IQR or > Q3 + 1.5*IQR\n")
  cat("   - Most robust for biological data with skewed distributions\n\n")
  
  cat("2.MAD Method (Median Absolute Deviation):\n")
  cat("   Leys et al.(2013).Journal of Experimental Social Psychology, 49(4), 764-766.\n")
  cat("   - Modified Z-score threshold: |Z| > 3.5\n")
  cat("   - More robust to extreme outliers than standard deviation\n\n")
  
  cat("Conservative Approach:\n")
  cat("   - Only values flagged by BOTH methods are considered outliers\n")
  cat("   - Two separate analyses conducted:\n")
  cat("     A) WITH outliers (included in regression calculations)\n")
  cat("     B) WITHOUT outliers (excluded from regression calculations)\n")
  cat("   - ALL plots show outliers marked in red\n\n")
  
  cat("Zero-Inflation Assessment:\n")
  cat("   Lambert, D.(1992).Technometrics, 34(1), 1-14.\n")
  cat("   - Compares observed proportion of zeros to expected (Poisson)\n")
  cat("   - Zero-inflated if observed > expected + 10% tolerance\n\n")
  
  cat("=================================================================\n\n")
  
  cat("SAMPLE SIZE SUMMARY\n")
  cat("-----------------------------------------------------------------\n")
  cat(paste0("Total sample size: ", outlier_analysis$n_total, "\n"))
  cat(paste0("Outliers identified: ", outlier_analysis$n_outliers, "\n"))
  cat(paste0("Clean sample size: ", outlier_analysis$n_clean, "\n"))
  cat(paste0("Proportion retained: ", 
             round(outlier_analysis$n_clean / outlier_analysis$n_total * 100, 2), "%\n\n"))
  
  if(outlier_analysis$n_outliers > 0) {
    cat(paste0("Outlier row indices: ", 
               paste(outlier_analysis$outlier_indices, collapse = ", "), "\n\n"))
  }
  
  cat("=================================================================\n\n")
  
  cat("OUTLIER DETECTION RESULTS BY VARIABLE\n")
  cat("-----------------------------------------------------------------\n\n")
  
  for(var in names(outlier_analysis$outlier_summary)) {
    summary <- outlier_analysis$outlier_summary[[var]]
    cat(paste0("Variable: ", var, "\n"))
    cat(paste0("  Outliers detected (IQR method): ", summary$n_outliers_iqr, "\n"))
    cat(paste0("  Outliers detected (MAD method): ", summary$n_outliers_mad, "\n"))
    cat(paste0("  Outliers detected (BOTH methods): ", summary$n_outliers_both, "\n"))
    
    if(summary$n_outliers_both > 0) {
      cat(paste0("  Outlier values: ", 
                 paste(round(summary$outlier_values, 2), collapse = ", "), "\n"))
      cat(paste0("  Outlier row indices: ", 
                 paste(summary$outlier_indices, collapse = ", "), "\n"))
    }
    cat("\n")
  }
  
  cat("=================================================================\n\n")
  
  cat("ZERO-INFLATION ANALYSIS\n")
  cat("-----------------------------------------------------------------\n\n")
  
  for(var in names(outlier_analysis$zero_inflation_summary)) {
    zi <- outlier_analysis$zero_inflation_summary[[var]]
    cat(paste0("Variable: ", var, "\n"))
    cat(paste0("  Total observations: ", zi$n_total, "\n"))
    cat(paste0("  Number of zeros: ", zi$n_zeros, "\n"))
    cat(paste0("  Proportion of zeros: ", round(zi$prop_zeros * 100, 2), "%\n"))
    
    if(!  is.na(zi$expected_zeros)) {
      cat(paste0("  Expected proportion (Poisson): ", 
                 round(zi$expected_zeros * 100, 2), "%\n"))
      cat(paste0("  Zero-inflated: ", ifelse(zi$zero_inflated, "YES", "NO"), "\n"))
      
      if(zi$zero_inflated) {
        cat("  Recommendation: Consider zero-inflated models\n")
        cat("  Zuur et al.(2009).Mixed Effects Models.Springer.\n")
      }
    } else {
      cat("  Expected proportion:  Cannot calculate\n")
    }
    cat("\n")
  }
  
  cat("=================================================================\n")
  
  sink()
}

# Write outlier reports
write_outlier_report(outlier_analysis_SM, "Sardinella maderensis", 
                     file.path(out4, "outlier_analysis_SM.txt"))
write_outlier_report(outlier_analysis_SA, "Sardinella aurita", 
                     file.path(out4, "outlier_analysis_SA.txt"))

cat("  Outlier analysis reports written\n\n")

# -----------------------------------------------------------------
# SECTION 13: TEXT REPORTS - STANDARD REGRESSION RESULTS
# -----------------------------------------------------------------

cat("STEP 9: Writing standard regression results...\n")

# Function to write results to text file
write_results <- function(results, species_name, filename, data_type) {
  sink(filename)
  cat(paste0("MICROPLASTIC AND PARASITE ANALYSIS - ", species_name, "\n"))
  cat(paste0("Analysis Type: ", data_type, "\n"))
  cat("=================================================================\n\n")
  cat("Date: 2026-01-16\n")
  cat("Analyst: Pedro-Morais-76\n\n")
  cat(paste0("Species: ", species_name, "\n"))
  cat("Data file: MP_Parasites_SM_SA_2026.xlsx\n\n")
  
  if(data_type == "WITH Outliers") {
    cat("NOTE: Outliers are INCLUDED in regression calculations\n\n")
  } else {
    cat("NOTE: Outliers are EXCLUDED from regression calculations\n\n")
  }
  
  cat("=================================================================\n\n")
  
  cat("STATISTICAL METHODS\n")
  cat("-----------------------------------------------------------------\n")
  cat("Model Selection:\n")
  cat("  Akaike, H.(1974).IEEE Transactions on Automatic Control, 19(6), 716-723.\n")
  cat("  - AIC used for model selection (lower AIC indicates better fit)\n\n")
  cat("Regression Analysis:\n")
  cat("  Zar, J.H.(2010).Biostatistical Analysis (5th ed.).Pearson.\n")
  cat("  - Linear, Quadratic, Logarithmic, Exponential, and Power models tested\n\n")
  cat("Significance Testing:\n")
  cat("  - R² > 0.10 AND p-value < 0.05 required for significance\n")
  cat("  Cohen, J.(1988).Statistical Power Analysis.Lawrence Erlbaum.\n\n")
  cat("R² vs Adjusted R²:\n")
  cat("  - R²: Proportion of variance explained by the model\n")
  cat("  - Adjusted R²:  R² adjusted for number of predictors (more conservative)\n")
  cat("  - Adjusted R² preferred for model comparison\n\n")
  
  cat("=================================================================\n\n")
  
  for(i in 1:length(results)) {
    cat(paste0("\n", i, ".", results[[i]]$x_name, " vs ", results[[i]]$y_name, "\n"))
    cat(paste(rep("-", 60), collapse = ""), "\n")
    cat(paste0("   Sample size (n): ", results[[i]]$n, "\n"))
    cat(paste0("   Best Model: ", results[[i]]$best_model, "\n"))
    cat(paste0("   R²: ", sprintf("%.3f", results[[i]]$r_squared), "\n"))
    cat(paste0("   Adjusted R²: ", sprintf("%.3f", results[[i]]$adj_r_squared), "\n"))
    cat(paste0("   AIC: ", sprintf("%.3f", results[[i]]$aic), "\n"))
    cat(paste0("   P-value: ", format.pval(results[[i]]$p_value, digits = 3), "\n"))
    cat(paste0("   Equation: ", results[[i]]$equation, "\n"))
    
    if(!  is.null(results[[i]]$all_models)) {
      cat("\n   All models tested:\n")
      for(model_name in names(results[[i]]$all_models)) {
        m <- results[[i]]$all_models[[model_name]]
        cat(paste0("   - ", m$name, ":\n"))
        cat(paste0("     R² = ", sprintf("%.3f", m$r_squared), "\n"))
        cat(paste0("     Adjusted R² = ", sprintf("%.3f", m$adj_r_squared), "\n"))
        cat(paste0("     AIC = ", sprintf("%.3f", m$aic), "\n"))
        cat(paste0("     P-value = ", format.pval(m$p_value, digits = 3), "\n"))
        cat(paste0("     Equation: ", m$equation, "\n"))
      }
    }
    cat("\n")
  }
  
  cat("\n=================================================================\n")
  cat("SUMMARY TABLE\n")
  cat("=================================================================\n\n")
  cat("Significance Criteria:  R² > 0.10 AND p-value < 0.05\n\n")
  
  cat(sprintf("%-3s %-28s %-12s %-8s %-10s %-10s %-6s %-40s %-8s\n",
              "No", "Relationship", "Best Model", "R²", "Adj R²", "AIC", "p-val", "Equation", "Signif"))
  cat(paste(rep("-", 145), collapse = ""), "\n")
  
  for(i in 1:length(results)) {
    rel_name <- paste0(results[[i]]$x_name, " vs ", results[[i]]$y_name)
    sig <- assess_significance(results[[i]])
    
    p_val <- ifelse(is.na(results[[i]]$p_value), "NA",
                    ifelse(results[[i]]$p_value < 0.001, "<.001",
                           sprintf("%.3f", results[[i]]$p_value)))
    
    eq <- results[[i]]$equation
    if(nchar(eq) > 38) eq <- paste0(substr(eq, 1, 35), "...")
    
    sig_status <- ifelse(sig$overall_significant, "YES", "NO")
    
    cat(sprintf("%-3d %-28s %-12s %8.3f %10.3f %10.3f %-6s %-40s %-8s\n",
                i, rel_name, results[[i]]$best_model,
                results[[i]]$r_squared, results[[i]]$adj_r_squared,
                results[[i]]$aic, p_val, eq, sig_status))
  }
  cat("\n")
  
  n_sig <- sum(sapply(results, function(r) assess_significance(r)$overall_significant))
  cat(paste0("Total Significant Relationships: ", n_sig, " out of ", length(results), 
             " (", round(n_sig/length(results)*100, 1), "%)\n"))
  
  cat("\n=================================================================\n")
  
  sink()
}

# Write results files
write_results(results_SM_with, "Sardinella maderensis", 
              file.path(out4, "model_comparison_results_SM_with_outliers.txt"), "WITH Outliers")
write_results(results_SM_without, "Sardinella maderensis", 
              file.path(out4, "model_comparison_results_SM_without_outliers.txt"), "WITHOUT Outliers")
write_results(results_SA_with, "Sardinella aurita", 
              file.path(out4, "model_comparison_results_SA_with_outliers.txt"), "WITH Outliers")
write_results(results_SA_without, "Sardinella aurita", 
              file.path(out4, "model_comparison_results_SA_without_outliers.txt"), "WITHOUT Outliers")

cat("  Standard regression results written\n\n")

# -----------------------------------------------------------------
# SECTION 14: TEXT REPORTS - ZERO-INFLATED MODEL SUMMARY
# -----------------------------------------------------------------

cat("STEP 10: Writing zero-inflated model summary...\n")

# Function to write zero-inflated model summary
write_zi_summary <- function(all_models, filename) {
  
  sink(filename)
  
  cat("=================================================================\n")
  cat("ZERO-INFLATED MODEL ANALYSIS - COMPREHENSIVE SUMMARY\n")
  cat("=================================================================\n\n")
  cat("Date: 2026-01-16\n")
  cat("Analyst: Pedro-Morais-76\n\n")
  cat("Project: Microplastic-Parasite Relationships\n")
  cat("Data file: MP_Parasites_SM_SA_2026.xlsx\n\n")
  
  cat("=================================================================\n")
  cat("METHODOLOGY\n")
  cat("=================================================================\n\n")
  
  cat("Zero-Inflated Models:\n")
  cat("  Models tested for each relationship:\n")
  cat("    1.Standard Poisson\n")
  cat("    2.Negative Binomial\n")
  cat("    3.Zero-Inflated Poisson (ZIP)\n")
  cat("    4.Zero-Inflated Negative Binomial (ZINB)\n")
  cat("    5.Hurdle Poisson\n")
  cat("    6.Hurdle Negative Binomial\n\n")
  
  cat("Model Selection:\n")
  cat("  - AIC (Akaike Information Criterion) - lower is better\n")
  cat("  - BIC (Bayesian Information Criterion) - lower is better\n\n")
  
  cat("References:\n")
  cat("  Lambert, D.(1992).Zero-inflated Poisson regression.Technometrics, 34(1), 1-14.\n")
  cat("  Zeileis, A., Kleiber, C., & Jackman, S.(2008).Regression models for count\n")
  cat("    data in R.Journal of Statistical Software, 27(8), 1-25.\n")
  cat("  Zuur, A.F., et al.(2009).Mixed Effects Models and Extensions in Ecology\n")
  cat("    with R.Springer.\n\n")
  
  cat("=================================================================\n")
  cat("MODEL COMPARISON TABLE\n")
  cat("=================================================================\n\n")
  
  cat(sprintf("%-25s %-20s %-8s %8s | %-10s %8s %8s\n",
              "Relationship", "Species", "n", "Zeros",
              "Best Model", "AIC", "BIC"))
  cat(paste(rep("-", 100), collapse = ""), "\n")
  
  for(model_name in names(all_models)) {
    m <- all_models[[model_name]]
    
    species_full <- if(m$species == "SM") "S.maderensis" else "S.aurita"
    relationship <- paste0(m$outcome, " ~ ", m$predictor)
    
    cat(sprintf("%-25s %-20s %8d %7.1f%% | %-10s %8.2f %8.2f\n",
                relationship, species_full, m$n_obs, m$prop_zeros*100,
                toupper(m$best_model_name), 
                m$best_model$aic, m$best_model$bic))
  }
  
  cat("\n")
  cat("=================================================================\n")
  cat("DETAILED MODEL RESULTS\n")
  cat("=================================================================\n\n")
  
  for(model_name in names(all_models)) {
    m <- all_models[[model_name]]
    
    species_full <- if(m$species == "SM") "Sardinella maderensis" else "Sardinella aurita"
    
    cat(paste0("\n", strrep("-", 65), "\n"))
    cat(paste0(species_full, ": ", m$outcome, " ~ ", m$predictor, "\n"))
    cat(paste0(strrep("-", 65), "\n\n"))
    
    cat(sprintf("Sample size:  %d\n", m$n_obs))
    cat(sprintf("Zeros: %d (%.1f%%)\n\n", m$n_zeros, m$prop_zeros*100))
    
    cat("Model Comparison:\n")
    for(model_type in c("poisson", "negbin", "zip", "zinb", "hurdle_pois", "hurdle_nb")) {
      if(!  is.null(m[[model_type]])) {
        marker <- if(model_type == m$best_model_name) " ***BEST***" else ""
        cat(sprintf("  %-20s:  AIC = %8.2f | BIC = %8.2f%s\n",
                    toupper(model_type), m[[model_type]]$aic, m[[model_type]]$bic, marker))
      }
    }
    
    cat(sprintf("\nBest Model: %s\n\n", toupper(m$best_model_name)))
    
    if(!  is.null(m$best_model$model)) {
      cat("Model Summary:\n")
      cat(paste(rep("-", 50), collapse = ""), "\n")
      print(summary(m$best_model$model))
      cat("\n")
    }
  }
  
  cat("\n=================================================================\n")
  cat("INTERPRETATION GUIDE\n")
  cat("=================================================================\n\n")
  
  cat("Model Types:\n\n")
  
  cat("1.Standard Poisson:\n")
  cat("   - Assumes variance = mean\n")
  cat("   - Use when:  No zero-inflation, no overdispersion\n\n")
  
  cat("2.Negative Binomial:\n")
  cat("   - Handles overdispersion (variance > mean)\n")
  cat("   - Use when: Overdispersed but not zero-inflated\n\n")
  
  cat("3.Zero-Inflated Poisson (ZIP):\n")
  cat("   - Two processes: structural zeros + Poisson counts\n")
  cat("   - Use when:  Excess zeros, variance ≈ mean\n\n")
  
  cat("4.Zero-Inflated Negative Binomial (ZINB):\n")
  cat("   - Two processes: structural zeros + overdispersed counts\n")
  cat("   - Use when: Excess zeros AND overdispersion\n\n")
  
  cat("5.Hurdle Poisson:\n")
  cat("   - Two parts: presence/absence + count (if present)\n")
  cat("   - Use when: Clear distinction between zero and non-zero\n\n")
  
  cat("6.Hurdle Negative Binomial:\n")
  cat("   - Two parts:  presence/absence + overdispersed count\n\n")
  
  cat("=================================================================\n")
  
  # Count which models were selected
  model_counts <- table(sapply(all_models, function(x) x$best_model_name))
  
  cat("RECOMMENDATIONS\n")
  cat("=================================================================\n\n")
  
  cat("Model Selection Summary:\n")
  for(model_type in names(model_counts)) {
    cat(sprintf("  %-20s: %d relationships\n", toupper(model_type), model_counts[model_type]))
  }
  
  cat("\n=================================================================\n")
  
  sink()
}

write_zi_summary(all_zi_models, file.path(out4, "zero_inflated_models_summary.txt"))

cat("  Zero-inflated model summary written\n\n")

# -----------------------------------------------------------------
# SECTION 15: TEXT REPORTS - SIGNIFICANCE ANALYSIS
# -----------------------------------------------------------------

cat("STEP 11: Writing significance analysis reports...\n")

# Function to write significance analysis files
write_significance_report <- function(results_with, results_without, 
                                      outlier_analysis, species_name, filename) {
  sink(filename)
  cat("=================================================================\n")
  cat(paste0("STATISTICAL SIGNIFICANCE ANALYSIS - ", species_name, "\n"))
  cat("=================================================================\n\n")
  cat("Date: 2026-01-16\n")
  cat("Analyst: Pedro-Morais-76\n\n")
  cat(paste0("Species: ", species_name, "\n"))
  cat("Data file: MP_Parasites_SM_SA_2026.xlsx\n\n")
  cat("=================================================================\n\n")
  
  cat("SIGNIFICANCE CRITERIA\n")
  cat("-----------------------------------------------------------------\n")
  cat("A relationship is considered statistically significant if:\n")
  cat("  1.R² > 0.10 (explains at least 10% of variance)\n")
  cat("  2.p-value < 0.05 (statistically significant at α = 0.05)\n")
  cat("  3.Both criteria must be satisfied simultaneously\n\n")
  cat("References:\n")
  cat("  Cohen, J.(1988).Statistical Power Analysis.Lawrence Erlbaum.\n")
  cat("  Field, A.(2013).Discovering Statistics Using IBM SPSS.Sage.\n\n")
  
  cat("=================================================================\n\n")
  
  cat("SAMPLE SIZE INFORMATION\n")
  cat("-----------------------------------------------------------------\n")
  cat(paste0("Total sample size: ", outlier_analysis$n_total, "\n"))
  cat(paste0("Outliers identified: ", outlier_analysis$n_outliers, "\n"))
  cat(paste0("Clean sample size: ", outlier_analysis$n_clean, "\n\n"))
  
  cat("=================================================================\n\n")
  
  cat("COMPREHENSIVE COMPARISON TABLE\n")
  cat("-----------------------------------------------------------------\n\n")
  
  cat(sprintf("%-3s %-28s %-12s %-8s %-10s %-10s %-8s %-6s | %-12s %-8s %-10s %-10s %-8s %-6s\n",
              "No", "Relationship", "Model", "R²", "Adj R²", "AIC", "p-val", "Sig? ",
              "Model", "R²", "Adj R²", "AIC", "p-val", "Sig?"))
  cat(sprintf("%-3s %-28s ", "", ""))
  cat(sprintf("%-60s | ", "WITH OUTLIERS"))
  cat(sprintf("%-60s\n", "WITHOUT OUTLIERS"))
  cat(paste(rep("=", 135), collapse = ""), "\n")
  
  for(i in 1:length(results_with)) {
    with_r <- results_with[[i]]
    without_r <- results_without[[i]]
    sig_with <- assess_significance(with_r)
    sig_without <- assess_significance(without_r)
    
    rel_name <- paste0(with_r$x_name, " vs ", with_r$y_name)
    
    p_with <- ifelse(is.na(with_r$p_value), "NA",
                     ifelse(with_r$p_value < 0.001, "<.001", sprintf("%.3f", with_r$p_value)))
    p_without <- ifelse(is.na(without_r$p_value), "NA",
                        ifelse(without_r$p_value < 0.001, "<.001", sprintf("%.3f", without_r$p_value)))
    
    cat(sprintf("%-3d %-28s %-12s %8.3f %10.3f %10.3f %-8s %-6s | %-12s %8.3f %10.3f %10.3f %-8s %-6s\n",
                i, rel_name,
                with_r$best_model, with_r$r_squared, with_r$adj_r_squared, with_r$aic, p_with,
                ifelse(sig_with$overall_significant, "YES", "NO"),
                without_r$best_model, without_r$r_squared, without_r$adj_r_squared, without_r$aic, p_without,
                ifelse(sig_without$overall_significant, "YES", "NO")))
  }
  
  cat("\n")
  cat("=================================================================\n\n")
  
  n_sig_with <- sum(sapply(results_with, function(r) assess_significance(r)$overall_significant))
  n_sig_without <- sum(sapply(results_without, function(r) assess_significance(r)$overall_significant))
  
  cat("SUMMARY\n")
  cat("-----------------------------------------------------------------\n")
  cat(paste0("WITH outliers: ", n_sig_with, " out of 12 significant (", 
             round(n_sig_with/12*100, 1), "%)\n"))
  cat(paste0("WITHOUT outliers:  ", n_sig_without, " out of 12 significant (", 
             round(n_sig_without/12*100, 1), "%)\n"))
  
  cat("\n=================================================================\n")
  
  sink()
}

write_significance_report(results_SM_with, results_SM_without, 
                          outlier_analysis_SM, "Sardinella maderensis", 
                          file.path(out4, "significance_analysis_SM.txt"))

write_significance_report(results_SA_with, results_SA_without, 
                          outlier_analysis_SA, "Sardinella aurita", 
                          file.path(out4, "significance_analysis_SA.txt"))

cat("  Significance analysis reports written\n\n")

# Add this function in BLOCK 3 or BLOCK 4, before it's called in SECTION 15

# Function to write comprehensive best approach recommendations report
write_best_approach_report <- function(recommendations, species_name, filename) {
  
  sink(filename)
  
  cat("=================================================================\n")
  cat("BEST ANALYTICAL APPROACH RECOMMENDATIONS\n")
  cat(paste0("Species: ", species_name, "\n"))
  cat("=================================================================\n\n")
  cat("Date: 2026-01-16\n")
  cat("Analyst: Pedro-Morais-76\n\n")
  cat("Data file: MP_Parasites_SM_SA_2026.xlsx\n\n")
  
  cat("=================================================================\n")
  cat("DECISION FRAMEWORK\n")
  cat("=================================================================\n\n")
  
  cat("This report evaluates each variable pair through a systematic\n")
  cat("four-step decision process:\n\n")
  
  cat("STEP 1: OUTLIER DETECTION\n")
  cat("  Decision: Should outlier detection be implemented?\n")
  cat("  Criteria:\n")
  cat("    - YES: If >5% of observations are outliers in either variable\n")
  cat("    - NO: If <5% outliers in both variables\n\n")
  
  cat("STEP 2: ZERO-INFLATION ASSESSMENT\n")
  cat("  Decision: Should zero-inflated models be used?\n")
  cat("  Criteria:\n")
  cat("    - YES:  Observed zeros exceed Poisson expectation + 10%\n")
  cat("    - CONSIDER: >30% zeros but within Poisson expectation\n")
  cat("    - NO:  <30% zeros\n\n")
  
  cat("STEP 3: OUTLIER INCLUSION/EXCLUSION\n")
  cat("  Decision: Should outliers be included or excluded?\n")
  cat("  Criteria:\n")
  cat("    - EXCLUDE: If delta-R2 > 0.05 AND delta-AIC > 2 (improvement)\n")
  cat("    - INCLUDE: If delta-R2 < -0.05 AND delta-AIC < -2 (worse without)\n")
  cat("    - EITHER: If minimal difference (default to INCLUDE)\n\n")
  
  cat("STEP 4: MODEL SELECTION\n")
  cat("  Decision: Standard regression or zero-inflated model?\n")
  cat("  Criteria:\n")
  cat("    - Zero-inflated: If delta-AIC > 2 vs standard regression\n")
  cat("    - Standard: Otherwise\n")
  cat("  Model types:  Linear, Quadratic, Logarithmic, Exponential, Power\n")
  cat("  ZI models: ZIP, ZINB, Hurdle Poisson, Hurdle NB\n\n")
  
  cat("=================================================================\n")
  cat("UNDERSTANDING OUTLIER DECISIONS\n")
  cat("=================================================================\n\n")
  
  cat("When outliers are detected, three possible decisions are made:\n\n")
  
  cat("+-------------------------------------------------------------------+\n")
  cat("| 1.OUTLIERS EXCLUDED (improved fit)                              |\n")
  cat("+-------------------------------------------------------------------+\n")
  cat("| When:  delta-R2 > +0.05 AND delta-AIC > +2                        |\n")
  cat("|                                                                   |\n")
  cat("| Meaning:                                                           |\n")
  cat("|   - Removing outliers SIGNIFICANTLY IMPROVES model fit           |\n")
  cat("|   - Outliers may represent measurement errors or extreme cases   |\n")
  cat("|   - Core biological relationship is clearer without them         |\n")
  cat("|                                                                   |\n")
  cat("| Example:                                                          |\n")
  cat("|   WITH outliers:      R2 = 0.15, AIC = 150                        |\n")
  cat("|   WITHOUT outliers:   R2 = 0.32, AIC = 135                        |\n")
  cat("|   Decision:  EXCLUDE (delta-R2 = +0.17, delta-AIC = +15)          |\n")
  cat("|                                                                   |\n")
  cat("| Interpretation:                                                   |\n")
  cat("|   Outliers obscure the underlying pattern.Removing them           |\n")
  cat("|   reveals a stronger, more reliable relationship.              |\n")
  cat("|                                                                   |\n")
  cat("| Manuscript text:                                                  |\n")
  cat("|   'Outliers were excluded from analysis as their removal          |\n")
  cat("|   significantly improved model fit (delta-R2 = +0.17,             |\n")
  cat("|   delta-AIC = +15), suggesting they represented edge cases        |\n")
  cat("|   not reflective of the core biological relationship.'            |\n")
  cat("+-------------------------------------------------------------------+\n\n")
  
  cat("+-------------------------------------------------------------------+\n")
  cat("| 2.OUTLIERS INCLUDED (better fit)                                  |\n")
  cat("+-------------------------------------------------------------------+\n")
  cat("| When: delta-R2 < -0.05 AND delta-AIC < -2                         |\n")
  cat("|                                                                   |\n")
  cat("| Meaning:                                                          |\n")
  cat("|   - Including outliers produces a BETTER model                   |\n")
  cat("|   - Outliers contain important biological information            |\n")
  cat("|   - Removing them LOSES explanatory power                        |\n")
  cat("|                                                                   |\n")
  cat("| Example:                                                          |\n")
  cat("|   WITH outliers:    R2 = 0.35, AIC = 120                         |\n")
  cat("|   WITHOUT outliers: R2 = 0.22, AIC = 135                         |\n")
  cat("|   Decision: INCLUDE (delta-R2 = -0.13, delta-AIC = -15)          |\n")
  cat("|                                                                   |\n")
  cat("| Interpretation:                                                   |\n")
  cat("|   'Outliers' represent genuine biological variation at the       |\n")
  cat("|   extremes.They are integral to understanding the full range    |\n")
  cat("|   of the ecological relationship.                     |\n")
  cat("|                                                                   |\n")
  cat("| Manuscript text:                                                  |\n")
  cat("|   'Outliers were retained in the analysis as their exclusion     |\n")
  cat("|   significantly reduced model fit (delta-R2 = -0.13,             |\n")
  cat("|   delta-AIC = -15), suggesting these values represent genuine    |\n")
  cat("|   biological variation rather than measurement errors.'          |\n")
  cat("+-------------------------------------------------------------------+\n\n")
  
  cat("+-------------------------------------------------------------------+\n")
  cat("| 3.OUTLIERS KEPT (minimal impact)                                |\n")
  cat("+-------------------------------------------------------------------+\n")
  cat("| When: |delta-R2| < 0.05 OR |delta-AIC| < 2                       |\n")
  cat("|                                                                   |\n")
  cat("| Meaning:                                                          |\n")
  cat("|   - Inclusion vs exclusion makes NEGLIGIBLE difference           |\n")
  cat("|   - Model is ROBUST to outlier presence                          |\n")
  cat("|   - No strong statistical reason to exclude                      |\n")
  cat("|                                                                   |\n")
  cat("| Example:                                                          |\n")
  cat("|   WITH outliers:    R2 = 0.18, AIC = 145                         |\n")
  cat("|   WITHOUT outliers:  R2 = 0.20, AIC = 143                         |\n")
  cat("|   Decision: KEEP (delta-R2 = +0.02, delta-AIC = +2)              |\n")
  cat("|                                                                   |\n")
  cat("| Interpretation:                                                   |\n")
  cat("|   Outliers neither help nor hurt the analysis.We keep them      |\n")
  cat("|   as a DEFAULT CHOICE for:                                         |\n")
  cat("|   - Methodological transparency (not cherry-picking data)        |\n")
  cat("|   - Maximum sample size                                          |\n")
  cat("|   - Scientific integrity                                         |\n")
  cat("|                                                                   |\n")
  cat("| Manuscript text:                                                  |\n")
  cat("|   'Although outliers were detected, their inclusion or           |\n")
  cat("|   exclusion had minimal impact on model performance              |\n")
  cat("|   (delta-R2 = 0.02, delta-AIC = 2).We retained all data         |\n")
  cat("|   points to maximize sample size and maintain analytical         |\n")
  cat("|   transparency.'                                                  |\n")
  cat("+-------------------------------------------------------------------+\n\n")
  
  cat("=================================================================\n")
  cat("KEY DISTINCTION\n")
  cat("=================================================================\n\n")
  
  cat("+------------------------+-----------------------------------------+\n")
  cat("| Decision Type          | Reason for Including Outliers           |\n")
  cat("+------------------------+-----------------------------------------+\n")
  cat("| Outliers INCLUDED      | ACTIVE CHOICE:  Improves model quality   |\n")
  cat("|                        | Statistical evidence supports inclusion |\n")
  cat("|                        |                                         |\n")
  cat("| Outliers KEPT          | DEFAULT CHOICE: Doesn't matter          |\n")
  cat("|                        | Kept for transparency & sample size     |\n")
  cat("+------------------------+-----------------------------------------+\n\n")
  
  cat("Both result in outliers being in the final model, but for\n")
  cat("DIFFERENT REASONS!\n\n")
  
  cat("References:\n")
  cat("  Barnett, V., & Lewis, T.(1994).Outliers in Statistical Data.\n")
  cat("    John Wiley & Sons.\n")
  cat("  Rousseeuw, P.J., & Hubert, M.(2011).Robust statistics for\n")
  cat("    outlier detection.WIREs Data Mining and Knowledge Discovery,\n")
  cat("    1(1), 73-79.\n\n")
  
  cat("=================================================================\n")
  cat("DETAILED RECOMMENDATIONS BY VARIABLE PAIR\n")
  cat("=================================================================\n\n")
  
  for(i in 1:length(recommendations)) {
    rec <- recommendations[[i]]
    
    cat(paste0(strrep("=", 65), "\n"))
    cat(paste0("PAIR ", rec$pair_number, ": ", rec$x_variable, " vs ", rec$y_variable, "\n"))
    cat(paste0(strrep("=", 65), "\n\n"))
    
    # Quick summary box
    cat("+-------------------------------------------------------------+\n")
    cat("| FINAL RECOMMENDATION                                        |\n")
    cat("+-------------------------------------------------------------+\n")
    cat(sprintf("| %-59s |\n", rec$recommendation_summary))
    cat("+-------------------------------------------------------------+\n\n")
    
    # STEP 1: Outlier Detection
    cat("STEP 1: OUTLIER DETECTION\n")
    cat("-----------------------------------------------------------------\n")
    cat(sprintf("Implement outlier detection:  %s\n", rec$implement_outlier_detection))
    cat(sprintf("  %s outliers detected:  %d (%.1f%%)\n", 
                rec$x_variable, rec$x_outliers_detected, 
                rec$x_outlier_proportion*100))
    cat(sprintf("  %s outliers detected: %d (%.1f%%)\n", 
                rec$y_variable, rec$y_outliers_detected, 
                rec$y_outlier_proportion*100))
    cat(sprintf("Reason: %s\n\n", rec$outlier_detection_reason))
    
    # STEP 2: Zero-Inflation
    cat("STEP 2: ZERO-INFLATION ASSESSMENT\n")
    cat("-----------------------------------------------------------------\n")
    cat(sprintf("Implement zero-inflation:  %s\n", rec$implement_zero_inflation))
    cat(sprintf("  %s zeros:  %d (%.1f%%)\n", 
                rec$y_variable, rec$y_zeros_count, 
                rec$y_zeros_proportion*100))
    cat(sprintf("  Zero-inflated:  %s\n", ifelse(rec$y_zero_inflated, "YES", "NO")))
    cat(sprintf("Reason: %s\n\n", rec$zero_inflation_reason))
    
    # STEP 3: Outlier Inclusion/Exclusion
    if(rec$implement_outlier_detection == "YES") {
      cat("STEP 3: OUTLIER INCLUSION/EXCLUSION DECISION\n")
      cat("-----------------------------------------------------------------\n")
      cat(sprintf("Decision: %s\n", rec$include_exclude_outliers))
      cat(sprintf("Reason: %s\n\n", rec$outlier_decision_reason))
      
      cat("Model Comparison:\n")
      cat(sprintf("  %-20s %10s %10s %10s %10s %8s\n", 
                  "Approach", "R2", "Adj R2", "AIC", "p-value", "Signif? "))
      cat(paste(rep("-", 70), collapse = ""), "\n")
      
      p_with <- ifelse(is.na(rec$with_outliers_pvalue), "NA",
                       ifelse(rec$with_outliers_pvalue < 0.001, "<.001",
                              sprintf("%.3f", rec$with_outliers_pvalue)))
      p_without <- ifelse(is.na(rec$without_outliers_pvalue), "NA",
                          ifelse(rec$without_outliers_pvalue < 0.001, "<.001",
                                 sprintf("%.3f", rec$without_outliers_pvalue)))
      
      cat(sprintf("  %-20s %10.3f %10.3f %10.2f %10s %8s\n", 
                  "WITH outliers", 
                  rec$with_outliers_r2, rec$with_outliers_adj_r2, 
                  rec$with_outliers_aic, p_with,
                  ifelse(rec$with_outliers_significant, "YES", "NO")))
      
      cat(sprintf("  %-20s %10.3f %10.3f %10.2f %10s %8s\n", 
                  "WITHOUT outliers", 
                  rec$without_outliers_r2, rec$without_outliers_adj_r2, 
                  rec$without_outliers_aic, p_without,
                  ifelse(rec$without_outliers_significant, "YES", "NO")))
      
      cat(sprintf("  %-20s %10.3f %10s %10.2f\n", 
                  "Improvement (delta)", 
                  rec$r2_improvement, "",
                  rec$aic_improvement))
      cat("\n")
      
      # Add interpretation based on decision type
      if(rec$include_exclude_outliers == "EXCLUDE") {
        cat("Interpretation:\n")
        cat("  Outliers obscure the underlying pattern.Removing them reveals\n")
        cat("  a stronger, more reliable relationship.\n\n")
      } else if(rec$include_exclude_outliers == "INCLUDE") {
        cat("Interpretation:\n")
        cat("  Outliers contain important biological information.They represent\n")
        cat("  genuine variation and are integral to the relationship.\n\n")
      } else if(rec$include_exclude_outliers == "EITHER (minimal difference)") {
        cat("Interpretation:\n")
        cat("  Model is robust to outlier presence.We keep outliers for\n")
        cat("  transparency and to maximize sample size.\n\n")
      }
      
    } else {
      cat("STEP 3: OUTLIER INCLUSION/EXCLUSION DECISION\n")
      cat("-----------------------------------------------------------------\n")
      cat(sprintf("Decision: %s\n", rec$include_exclude_outliers))
      cat(sprintf("Reason: %s\n\n", rec$outlier_decision_reason))
    }
    
    # STEP 4: Final Model Selection
    cat("STEP 4: FINAL MODEL SELECTION\n")
    cat("-----------------------------------------------------------------\n")
    cat(sprintf("Recommended model: %s\n", rec$final_model_recommendation))
    
    if(rec$zi_model_available) {
      cat("\nModel Comparison (Standard vs Zero-Inflated):\n")
      cat(sprintf("  Standard %s:    AIC = %.2f\n", 
                  rec$recommended_model_type, rec$recommended_aic))
      cat(sprintf("  Zero-Inflated %s: AIC = %.2f\n", 
                  rec$zi_best_model, rec$zi_aic))
      cat(sprintf("  AIC Difference: %.2f\n", rec$recommended_aic - rec$zi_aic))
    }
    
    cat(sprintf("\nReason:  %s\n\n", rec$final_recommendation_reason))
    
    # Summary Statistics
    cat("SELECTED MODEL STATISTICS\n")
    cat("-----------------------------------------------------------------\n")
    cat(sprintf("Model type: %s\n", rec$recommended_model_type))
    if(!is.null(rec$is_zi_model) && rec$is_zi_model) {
      cat(sprintf("Pseudo-R2 (McFadden): %.3f\n", rec$recommended_r2))
    } else {
      cat(sprintf("R2: %.3f\n", rec$recommended_r2))
      cat(sprintf("Adjusted R2: %.3f\n", rec$recommended_adj_r2))
    }
    cat(sprintf("AIC: %.2f\n", rec$recommended_aic))
    
    p_rec <- ifelse(is.na(rec$recommended_pvalue), "NA",
                    ifelse(rec$recommended_pvalue < 0.001, "<.001",
                           sprintf("%.3f", rec$recommended_pvalue)))
    cat(sprintf("P-value: %s\n", p_rec))
    cat(sprintf("Statistically significant: %s\n", 
                ifelse(! is.na(rec$recommended_pvalue) && !is.na(rec$recommended_r2) &&
                         rec$recommended_pvalue < 0.05 && rec$recommended_r2 > 0.1, 
                       "YES", "NO")))
    
    cat("\n\n")
  }
  
  # ========================================
  # SUMMARY TABLE
  # ========================================
  
  cat(strrep("=", 65), "\n")
  cat("SUMMARY TABLE:  ALL VARIABLE PAIRS\n")
  cat(strrep("=", 65), "\n\n")
  
  cat(sprintf("%-3s %-28s %-12s %-12s %-20s\n",
              "No", "Relationship", "Outliers? ", "ZI?", "Recommended Model"))
  cat(paste(rep("-", 80), collapse = ""), "\n")
  
  for(i in 1:length(recommendations)) {
    rec <- recommendations[[i]]
    rel_name <- paste0(rec$x_variable, " vs ", rec$y_variable)
    
    outlier_decision <- ifelse(rec$implement_outlier_detection == "YES",
                               rec$include_exclude_outliers,
                               "Not needed")
    
    zi_decision <- rec$implement_zero_inflation
    
    cat(sprintf("%-3d %-28s %-12s %-12s %-20s\n",
                rec$pair_number, rel_name, outlier_decision, zi_decision,
                rec$final_model_recommendation))
  }
  
  cat("\n")
  
  # ========================================
  # KEY FINDINGS
  # ========================================
  
  cat(strrep("=", 65), "\n")
  cat("KEY FINDINGS\n")
  cat(strrep("=", 65), "\n\n")
  
  # Count recommendations
  n_outlier_exclude <- sum(sapply(recommendations, function(r) 
    r$include_exclude_outliers == "EXCLUDE"))
  n_outlier_include <- sum(sapply(recommendations, function(r) 
    r$include_exclude_outliers == "INCLUDE"))
  n_outlier_kept <- sum(sapply(recommendations, function(r) 
    grepl("EITHER.*minimal", r$include_exclude_outliers)))
  n_zi_recommended <- sum(sapply(recommendations, function(r) 
    grepl("ZIP|ZINB|HURDLE", toupper(r$final_model_recommendation))))
  n_significant <- sum(sapply(recommendations, function(r) 
    !is.na(r$recommended_pvalue) && !is.na(r$recommended_r2) && 
      r$recommended_pvalue < 0.05 && r$recommended_r2 > 0.1))
  
  cat(sprintf("Total variable pairs analyzed: %d\n\n", length(recommendations)))
  
  cat("Outlier Treatment:\n")
  cat(sprintf("  - EXCLUDE outliers (improved fit): %d pairs\n", n_outlier_exclude))
  cat(sprintf("  - INCLUDE outliers (better fit): %d pairs\n", n_outlier_include))
  cat(sprintf("  - KEPT outliers (minimal impact): %d pairs\n", n_outlier_kept))
  cat(sprintf("  - Not applicable: %d pairs\n\n", 
              length(recommendations) - n_outlier_exclude - n_outlier_include - n_outlier_kept))
  
  cat("Zero-Inflation Treatment:\n")
  cat(sprintf("  - Zero-inflated models recommended: %d pairs\n", n_zi_recommended))
  cat(sprintf("  - Standard regression sufficient: %d pairs\n\n", 
              length(recommendations) - n_zi_recommended))
  
  cat("Statistical Significance:\n")
  cat(sprintf("  - Statistically significant relationships: %d/%d (%.1f%%)\n", 
              n_significant, length(recommendations),
              n_significant/length(recommendations)*100))
  cat(sprintf("  - Non-significant relationships: %d/%d\n\n", 
              length(recommendations) - n_significant, length(recommendations)))
  
  cat("=================================================================\n")
  cat("END OF RECOMMENDATIONS REPORT\n")
  cat("=================================================================\n")
  
  sink()
}

# -----------------------------------------------------------------
# SECTION 16: TEXT REPORTS - BEST APPROACH RECOMMENDATIONS
# -----------------------------------------------------------------

cat("STEP 12: Writing best approach recommendations...\n")

# Note: The write_best_approach_report function is extensive (500+ lines)
# and has been defined earlier with the ASCII-safe box characters.
# It includes the comprehensive outlier decision explanation.

# Write comprehensive recommendation reports
write_best_approach_report(recommendations_SM, "Sardinella maderensis",
                           file.path(out4, "best_approach_recommendations_SM.txt"))

write_best_approach_report(recommendations_SA, "Sardinella aurita",
                           file.path(out4, "best_approach_recommendations_SA.txt"))

cat("  Best approach recommendation reports written\n\n")

# -----------------------------------------------------------------
# SECTION 17: TEXT REPORTS - USER GUIDE FOR RECOMMENDED PLOTS
# -----------------------------------------------------------------

cat("STEP 13: Writing user guide for recommended plots...\n")

# Function to create plot guide
write_recommended_plots_guide <- function(recommendations_SM, recommendations_SA, filename) {
  
  sink(filename)
  
  cat("=================================================================\n")
  cat("RECOMMENDED APPROACH PLOTS - USER GUIDE\n")
  cat("=================================================================\n\n")
  cat("Date: 2026-01-16\n")
  cat("Analyst: Pedro-Morais-76\n\n")
  
  cat("=================================================================\n")
  cat("OVERVIEW\n")
  cat("=================================================================\n\n")
  
  cat("These plots represent the BEST ANALYTICAL APPROACH for each\n")
  cat("variable pair, based on the systematic evaluation in STEP 4.\n\n")
  
  cat("Files generated:\n")
  cat("  - microplastic_parasite_SM_recommended_approach.tiff\n")
  cat("  - microplastic_parasite_SA_recommended_approach.tiff\n\n")
  
  cat("=================================================================\n")
  cat("PLOT INTERPRETATION\n")
  cat("=================================================================\n\n")
  
  cat("Visual Elements:\n")
  cat("  • Gray points: Normal observations\n")
  cat("  • Red points: Outliers (always shown for transparency)\n")
  cat("  • Regression line: Based on recommended model\n")
  cat("  • Shaded area: 95% confidence interval\n\n")
  
  cat("Subtitle Information (below each plot title):\n")
  cat("  - Model type (e.g., Linear, Quadratic, ZIP, ZINB)\n")
  cat("  - Adjusted R² value\n")
  cat("  - p-value\n")
  cat("  - Outlier treatment status\n\n")
  
  cat("Outlier Treatment Annotations:\n")
  cat("  'No outliers':\n")
  cat("    - No outliers detected for this variable pair\n")
  cat("    - All data used in regression\n\n")
  
  cat("  'Outliers excluded (n=X)':\n")
  cat("    - Red points shown but NOT used in regression\n")
  cat("    - Regression line calculated without outliers\n")
  cat("    - Excluding improved model fit significantly\n\n")
  
  cat("  'Outliers included (n=X)':\n")
  cat("    - Red points shown AND used in regression\n")
  cat("    - Regression line calculated with all data\n")
  cat("    - Including outliers provides better model\n\n")
  
  cat("  'Outliers kept (n=X, minimal impact)':\n")
  cat("    - Red points shown AND used in regression\n")
  cat("    - Inclusion/exclusion made minimal difference\n")
  cat("    - Kept for transparency and sample size\n\n")
  
  cat("=================================================================\n")
  cat("RECOMMENDATIONS FOR MANUSCRIPT\n")
  cat("=================================================================\n\n")
  
  cat("For publication, we recommend:\n\n")
  
  cat("MAIN FIGURES:\n")
  cat("  Use the RECOMMENDED APPROACH plots\n")
  cat("  (microplastic_parasite_SM/SA_recommended_approach.tiff)\n\n")
  
  cat("SUPPLEMENTARY MATERIALS:\n")
  cat("  Include WITH and WITHOUT outliers plots to show:\n")
  cat("  - Transparency in data treatment\n")
  cat("  - Robustness of findings\n")
  cat("  - Sensitivity to outliers\n\n")
  
  cat("METHODS SECTION:\n")
  cat("  Cite:  'best_approach_recommendations_[species].txt'\n")
  cat("  Explain decision criteria for each variable pair\n\n")
  
  cat("=================================================================\n")
  cat("END OF USER GUIDE\n")
  cat("=================================================================\n")
  
  sink()
}

write_recommended_plots_guide(recommendations_SM, recommendations_SA,
                              file.path(out4, "recommended_plots_user_guide.txt"))

cat("  User guide for recommended plots written\n\n")

# -----------------------------------------------------------------
# SECTION 18: FINAL SUMMARY AND COMPLETION
# -----------------------------------------------------------------

cat("\n")
cat("=================================================================\n")
cat("COMPLETE ANALYSIS FINISHED\n")
cat("=================================================================\n\n")
cat("OUTPUT FILES CREATED (24 files total):\n")
cat("--------------------------------------\n\n")

cat("OUTLIER ANALYSIS (2 files):\n")
cat("  1.outlier_analysis_SM.txt\n")
cat("  2.outlier_analysis_SA.txt\n\n")

cat("STANDARD REGRESSION MODELS (4 files):\n")
cat("  3.model_comparison_results_SM_with_outliers.txt\n")
cat("  4.model_comparison_results_SM_without_outliers.txt\n")
cat("  5.model_comparison_results_SA_with_outliers.txt\n")
cat("  6.model_comparison_results_SA_without_outliers.txt\n\n")

cat("SIGNIFICANCE ANALYSIS (2 files):\n")
cat("  7.significance_analysis_SM.txt\n")
cat("  8.significance_analysis_SA.txt\n\n")

cat("ZERO-INFLATED MODELS (1 file):\n")
cat("  9.zero_inflated_models_summary.txt\n\n")

cat("BEST APPROACH RECOMMENDATIONS (3 files):\n")
cat("  10.best_approach_recommendations_SM.txt\n")
cat("  11.best_approach_recommendations_SA.txt\n")
cat("  12.recommended_plots_user_guide.txt\n\n")

cat("PLOTS - RECOMMENDED APPROACH (2 files, 300 dpi TIFF):\n")
cat("  13.microplastic_parasite_SM_recommended_approach.tiff\n")
cat("  14.microplastic_parasite_SA_recommended_approach.tiff\n\n")

cat("PLOTS - STANDARD REGRESSION (4 files, 300 dpi TIFF):\n")
cat("  15.microplastic_parasite_SM_with_outliers.tiff\n")
cat("  16.microplastic_parasite_SM_without_outliers.tiff\n")
cat("  17.microplastic_parasite_SA_with_outliers.tiff\n")
cat("  18.microplastic_parasite_SA_without_outliers.tiff\n\n")

cat("PLOTS - ZERO-INFLATED MODELS (2 files, 300 dpi TIFF):\n")
cat("  19.zero_inflated_plots_SM.tiff\n")
cat("  20.zero_inflated_plots_SA.tiff\n\n")

cat("PLOTS - LENGTH-WEIGHT RELATIONSHIP (1 file, 300 dpi TIFF):\n")
cat("  21.length_weight_both_species_recommended.tiff\n\n")

cat("=================================================================\n")
cat("SUMMARY STATISTICS\n")
cat("=================================================================\n\n")

cat("SARDINELLA MADERENSIS:\n")
cat("-----------------------------------------------------------------\n")
cat(paste0("Total sample size: ", outlier_analysis_SM$n_total, "\n"))
cat(paste0("Outliers identified: ", outlier_analysis_SM$n_outliers, 
           " (", round(outlier_analysis_SM$n_outliers/outlier_analysis_SM$n_total*100, 1), "%)\n"))
cat(paste0("Clean sample size: ", outlier_analysis_SM$n_clean, "\n\n"))

n_sig_SM_with <- sum(sapply(results_SM_with, function(r) assess_significance(r)$overall_significant))
n_sig_SM_without <- sum(sapply(results_SM_without, function(r) assess_significance(r)$overall_significant))

cat("Significant Relationships:\n")
cat(paste0("  WITH outliers: ", n_sig_SM_with, "/12 (", 
           round(n_sig_SM_with/12*100, 1), "%)\n"))
cat(paste0("  WITHOUT outliers: ", n_sig_SM_without, "/12 (", 
           round(n_sig_SM_without/12*100, 1), "%)\n\n"))

cat("SARDINELLA AURITA:\n")
cat("-----------------------------------------------------------------\n")
cat(paste0("Total sample size: ", outlier_analysis_SA$n_total, "\n"))
cat(paste0("Outliers identified: ", outlier_analysis_SA$n_outliers, 
           " (", round(outlier_analysis_SA$n_outliers/outlier_analysis_SA$n_total*100, 1), "%)\n"))
cat(paste0("Clean sample size: ", outlier_analysis_SA$n_clean, "\n\n"))

n_sig_SA_with <- sum(sapply(results_SA_with, function(r) assess_significance(r)$overall_significant))
n_sig_SA_without <- sum(sapply(results_SA_without, function(r) assess_significance(r)$overall_significant))

cat("Significant Relationships:\n")
cat(paste0("  WITH outliers: ", n_sig_SA_with, "/12 (", 
           round(n_sig_SA_with/12*100, 1), "%)\n"))
cat(paste0("  WITHOUT outliers:  ", n_sig_SA_without, "/12 (", 
           round(n_sig_SA_without/12*100, 1), "%)\n\n"))

cat("ZERO-INFLATED MODELS:\n")
cat("-----------------------------------------------------------------\n")
model_counts <- table(sapply(all_zi_models, function(x) x$best_model_name))
cat("Best Models Selected:\n")
for(model_type in names(sort(model_counts, decreasing = TRUE))) {
  cat(sprintf("  %-20s: %2d relationships (%.0f%%)\n", 
              toupper(model_type), 
              model_counts[model_type],
              model_counts[model_type]/length(all_zi_models)*100))
}

cat("\n=================================================================\n")
cat("⭐ RECOMMENDED PLOTS FOR PUBLICATION ⭐\n")
cat("=================================================================\n\n")

cat("Main Figures (use these):\n")
cat("  • microplastic_parasite_SM_recommended_approach.tiff\n")
cat("  • microplastic_parasite_SA_recommended_approach.tiff\n\n")

cat("These plots show the OPTIMAL analytical approach for each\n")
cat("variable pair based on systematic evaluation.\n\n")

cat("Supporting Documentation:\n")
cat("  • best_approach_recommendations_SM.txt (detailed justification)\n")
cat("  • best_approach_recommendations_SA.txt (detailed justification)\n")
cat("  • recommended_plots_user_guide.txt (interpretation guide)\n\n")

cat("=================================================================\n")
cat("ALL ANALYSES COMPLETE!\n")
cat("=================================================================\n\n")

cat("All output files have been generated in the working directory.\n")
cat("Review the summary files for detailed statistical results.\n\n")

cat("Key Files to Review:\n")
cat("  - best_approach_recommendations_SM.txt\n")
cat("  - best_approach_recommendations_SA.txt\n")
cat("  - recommended_plots_user_guide.txt\n")
cat("  - zero_inflated_models_summary.txt\n\n")

cat("=================================================================\n")

# =================================================================
# SECTION 19:  GENERATE METHODOLOGY DOCUMENT
# =================================================================

cat("STEP 14:  Generating methodology and references document...\n")

# Source the methodology file
methodology_file <- "R/Sardinella_MP_Statistical_Methods.R"

if(file.exists(methodology_file)) {
  source(methodology_file)
  cat("  Methodology document generated successfully\n\n")
} else {
  cat("  WARNING: Methodology file not found:", methodology_file, "\n")
  cat("  Please ensure the file is in the working directory:\n")
  cat("  ", getwd(), "\n\n")
}

cat("=================================================================\n")
cat("ALL ANALYSES AND DOCUMENTATION COMPLETE!\n")
cat("=================================================================\n")

# End of script