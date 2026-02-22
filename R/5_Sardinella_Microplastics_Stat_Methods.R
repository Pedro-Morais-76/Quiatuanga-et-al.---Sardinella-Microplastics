# =======================================================================
# MICROPLASTICS AND PARASITES - STATISTICAL ANALYSIS METHODOLOGY DOCUMENT
# =======================================================================
# Author: Pedro Morais
# Date: 2026-02-19
#
# STATISTICAL ANALYSIS METHODOLOGY DOCUMENT
# Comprehensive Step-by-Step Summary with References
# Output directory for Script 5
# =================================================================

out5 <- "output/Script_5"
if (!dir.exists(out5)) dir.create(out5, recursive = TRUE)

write_methodology <- function(filename) {
  sink(filename)
  cat("=================================================================\n")
  cat("STATISTICAL ANALYSIS METHODOLOGY\n")
  cat("Step-by-Step Summary with References\n")
  cat("=================================================================\n\n")
  cat("Date: 2026-01-17\n")
  cat("Analyst: Pedro-Morais-76\n\n")
  cat("Project: Microplastic and Parasite Relationships in Sardinella spp.\n")
  cat("Data file: MP_Parasites_SM_SA_2026.xlsx\n\n")
  cat("=================================================================\n\n")
  
  cat("OVERVIEW\n")
  cat("-----------------------------------------------------------------\n")
  cat("This document provides a comprehensive, step-by-step description\n")
  cat("of the statistical analyses performed, including methodological\n")
  cat("justification and key references.\n\n")
  
  cat("=================================================================\n\n")
  
  cat("STEP 1: DATA PREPARATION AND EXPLORATION\n")
  cat("-----------------------------------------------------------------\n")
  cat("Objective: Import, clean, and explore the dataset\n\n")
  
  cat("Actions:\n")
  cat("  a) Data import from Excel file\n")
  cat("  b) Variable calculation (Total_MP, Total_Parasites)\n")
  cat("  c) Species-specific data separation (SM and SA)\n")
  cat("  d) Missing value assessment\n\n")
  
  cat("Reference:\n")
  cat("  Zuur, A.F., Ieno, E.N., & Elphick, C.S.(2010).A protocol for\n")
  cat("  data exploration to avoid common statistical problems.Methods\n")
  cat("  in Ecology and Evolution, 1(1), 3-14.\n")
  cat("  DOI: 10.1111/j.2041-210X.2009.00001.x\n\n")
  
  cat("=================================================================\n\n")
  
  cat("STEP 2: OUTLIER DETECTION\n")
  cat("-----------------------------------------------------------------\n")
  cat("Objective: Identify outliers using robust statistical methods\n\n")
  
  cat("Methods Applied:\n\n")
  
  cat("  2.1 Interquartile Range (IQR) Method\n")
  cat("      Formula:  Outliers if x < Q1 - 1.5*IQR or x > Q3 + 1.5*IQR\n")
  cat("      Reference:\n")
  cat("        Tukey, J.W.(1977).Exploratory Data Analysis.\n")
  cat("        Addison-Wesley Publishing Company.\n")
  cat("        ISBN: 978-0201076165\n\n")
  
  cat("  2.2 Median Absolute Deviation (MAD) Method\n")
  cat("      Formula: Modified Z-score = 0.6745 * |x - median| / MAD\n")
  cat("      Threshold: |Z| > 3.5\n")
  cat("      Reference:\n")
  cat("        Leys, C., Ley, C., Klein, O., Bernard, P., & Licata, L.(2013).\n")
  cat("        Detecting outliers:  Do not use standard deviation around the mean,\n")
  cat("        use absolute deviation around the median.Journal of Experimental\n")
  cat("        Social Psychology, 49(4), 764-766.\n")
  cat("        DOI:  10.1016/j.jesp.2013.03.013\n\n")
  
  cat("  2.3 Conservative Approach\n")
  cat("      - Only values flagged by BOTH methods considered outliers\n")
  cat("      - Reduces false positive rate\n")
  cat("      - Improves reliability of outlier identification\n\n")
  
  cat("Justification:\n")
  cat("  Using multiple methods increases confidence in outlier identification\n")
  cat("  and reduces the risk of incorrectly classifying legitimate extreme\n")
  cat("  values as outliers (Rousseeuw & Hubert, 2011).\n\n")
  
  cat("Reference:\n")
  cat("  Rousseeuw, P.J., & Hubert, M.(2011).Robust statistics for outlier\n")
  cat("  detection.Wiley Interdisciplinary Reviews: Data Mining and Knowledge\n")
  cat("  Discovery, 1(1), 73-79.\n")
  cat("  DOI: 10.1002/widm.2\n\n")
  
  cat("=================================================================\n\n")
  
  cat("STEP 3: ZERO-INFLATION ASSESSMENT\n")
  cat("-----------------------------------------------------------------\n")
  cat("Objective: Determine if count data exhibits zero-inflation\n\n")
  
  cat("Method:\n")
  cat("  - Compare observed proportion of zeros to expected under Poisson\n")
  cat("  - Zero-inflated if:  observed > expected + 10% tolerance\n\n")
  
  cat("Reference:\n")
  cat("  Lambert, D.(1992).Zero-inflated Poisson regression, with an\n")
  cat("  application to defects in manufacturing.Technometrics, 34(1), 1-14.\n")
  cat("  DOI: 10.2307/1269547\n\n")
  
  cat("Alternative Models (if zero-inflation detected):\n")
  cat("  - Zero-Inflated Poisson (ZIP)\n")
  cat("  - Zero-Inflated Negative Binomial (ZINB)\n")
  cat("  - Hurdle models\n\n")
  
  cat("Reference:\n")
  cat("  Zuur, A.F., Ieno, E.N., Walker, N.J., Saveliev, A.A., & Smith, G.M.\n")
  cat("  (2009).Mixed Effects Models and Extensions in Ecology with R.\n")
  cat("  Springer Science & Business Media.\n")
  cat("  ISBN: 978-0387874579\n\n")
  
  cat("=================================================================\n\n")
  
  cat("STEP 4: DUAL ANALYSIS APPROACH\n")
  cat("-----------------------------------------------------------------\n")
  cat("Objective: Assess impact of outliers on relationships\n\n")
  
  cat("Two Parallel Analyses:\n\n")
  
  cat("  Analysis A: WITH Outliers\n")
  cat("    - All data points included in regression models\n")
  cat("    - Outliers marked in red on plots\n")
  cat("    - Provides complete data picture\n\n")
  
  cat("  Analysis B: WITHOUT Outliers\n")
  cat("    - Outliers excluded from regression calculations\n")
  cat("    - Outliers still shown in plots (marked in red)\n")
  cat("    - Tests robustness of relationships\n\n")
  
  cat("Justification:\n")
  cat("  Comparing results WITH and WITHOUT outliers helps determine:\n")
  cat("  1.Whether relationships are driven by extreme values\n")
  cat("  2.Robustness of observed patterns\n")
  cat("  3.Whether outliers represent data errors or biological variation\n\n")
  
  cat("Reference:\n")
  cat("  Barnett, V., & Lewis, T.(1994).Outliers in Statistical Data\n")
  cat("  (3rd ed.).John Wiley & Sons.\n")
  cat("  ISBN: 978-0471930945\n\n")
  
  cat("=================================================================\n\n")
  
  cat("STEP 5: STANDARD REGRESSION MODEL SELECTION\n")
  cat("-----------------------------------------------------------------\n")
  cat("Objective:  Identify best-fitting model for each relationship\n\n")
  
  cat("Models Tested:\n\n")
  
  cat("  1.Linear Model:  y = a + bx\n")
  cat("     - Simplest relationship\n")
  cat("     - Assumes constant rate of change\n\n")
  
  cat("  2.Quadratic Model: y = a + bx + cx^2\n")
  cat("     - Allows for curved relationships\n")
  cat("     - Can capture non-linear patterns\n\n")
  
  cat("  3.Logarithmic Model: y = a + b*log(x)\n")
  cat("     - Appropriate when effect diminishes with increasing x\n")
  cat("     - Common in ecological relationships\n\n")
  
  cat("  4.Exponential Model: ln(y) = a + bx\n")
  cat("     - Appropriate for multiplicative growth\n")
  cat("     - Common in biological processes\n\n")
  
  cat("  5.Power Model: ln(y) = a + b*ln(x)\n")
  cat("     - Allometric relationships\n")
  cat("     - Scale-independent relationships\n\n")
  
  cat("Model Selection Criterion:\n")
  cat("  Akaike Information Criterion (AIC)\n")
  cat("  - Lower AIC indicates better model fit\n")
  cat("  - Balances goodness-of-fit with model complexity\n")
  cat("  - Penalizes overfitting\n\n")
  
  cat("Reference:\n")
  cat("  Akaike, H.(1974).A new look at the statistical model identification.\n")
  cat("  IEEE Transactions on Automatic Control, 19(6), 716-723.\n")
  cat("  DOI: 10.1109/TAC.1974.1100705\n\n")
  
  cat("Additional Reference:\n")
  cat("  Burnham, K.P., & Anderson, D.R.(2002).Model Selection and\n")
  cat("  Multimodel Inference: A Practical Information-Theoretic Approach\n")
  cat("  (2nd ed.).Springer-Verlag.\n")
  cat("  ISBN: 978-0387953649\n\n")
  
  cat("=================================================================\n\n")
  
  cat("STEP 6: ZERO-INFLATED MODEL FITTING\n")
  cat("-----------------------------------------------------------------\n")
  cat("Objective: Account for excess zeros in count data\n\n")
  
  cat("Models Tested:\n\n")
  
  cat("  1.Standard Poisson\n")
  cat("     - Baseline model\n")
  cat("     - Assumes variance = mean\n\n")
  
  cat("  2.Negative Binomial (NB)\n")
  cat("     - Handles overdispersion\n")
  cat("     - Variance > mean allowed\n\n")
  
  cat("  3.Zero-Inflated Poisson (ZIP)\n")
  cat("     - Two processes: structural zeros + Poisson counts\n")
  cat("     - Appropriate when excess zeros present\n\n")
  
  cat("  4.Zero-Inflated Negative Binomial (ZINB)\n")
  cat("     - Combines zero-inflation with overdispersion\n")
  cat("     - Most flexible approach\n\n")
  
  cat("  5.Hurdle Poisson\n")
  cat("     - Two-part model: presence/absence + count\n")
  cat("     - All zeros from one process\n\n")
  
  cat("  6.Hurdle Negative Binomial\n")
  cat("     - Hurdle approach with overdispersion\n\n")
  
  cat("References:\n")
  cat("  Lambert, D.(1992).Zero-inflated Poisson regression.\n")
  cat("    Technometrics, 34(1), 1-14.\n\n")
  
  cat("  Zeileis, A., Kleiber, C., & Jackman, S.(2008).Regression models\n")
  cat("    for count data in R.Journal of Statistical Software, 27(8), 1-25.\n\n")
  
  cat("  Mullahy, J.(1986).Specification and testing of some modified\n")
  cat("    count data models.Journal of Econometrics, 33(3), 341-365.\n\n")
  
  cat("=================================================================\n\n")
  
  cat("STEP 7: REGRESSION ANALYSIS\n")
  cat("-----------------------------------------------------------------\n")
  cat("Objective: Quantify relationships between variables\n\n")
  
  cat("Statistical Measures:\n\n")
  
  cat("  7.1 Coefficient of Determination (R-squared)\n")
  cat("      - Proportion of variance explained by the model\n")
  cat("      - Range: 0 to 1 (0% to 100%)\n")
  cat("      - Interpretation:\n")
  cat("        * < 0.10: Negligible\n")
  cat("        * 0.10-0.30:  Weak\n")
  cat("        * 0.30-0.50: Moderate\n")
  cat("        * 0.50-0.70: Strong\n")
  cat("        * > 0.70: Very Strong\n\n")
  
  cat("      Reference:\n")
  cat("        Cohen, J.(1988).Statistical Power Analysis for the Behavioral\n")
  cat("        Sciences (2nd ed.).Lawrence Erlbaum Associates.\n")
  cat("        ISBN: 978-0805802832\n\n")
  
  cat("  7.2 Adjusted R-squared\n")
  cat("      - R-squared adjusted for number of predictors\n")
  cat("      - Prevents inflation with additional variables\n")
  cat("      - More conservative than R-squared\n")
  cat("      - Preferred for model comparison\n\n")
  
  cat("  7.3 P-value\n")
  cat("      - Probability of observing data if null hypothesis true\n")
  cat("      - Threshold: p < 0.05 (alpha = 0.05)\n")
  cat("      - Tests whether relationship differs from zero\n\n")
  
  cat("Reference:\n")
  cat("  Zar, J.H.(2010).Biostatistical Analysis (5th ed.).\n")
  cat("  Pearson Prentice Hall.\n")
  cat("  ISBN: 978-0131008465\n\n")
  
  cat("=================================================================\n\n")
  
  cat("STEP 8: SIGNIFICANCE TESTING\n")
  cat("-----------------------------------------------------------------\n")
  cat("Objective: Determine statistical significance of relationships\n\n")
  
  cat("Dual Criteria Approach:\n")
  cat("  A relationship is significant if BOTH conditions met:\n\n")
  
  cat("  Criterion 1: R-squared > 0.10\n")
  cat("    - Ensures practical significance\n")
  cat("    - Model explains at least 10% of variance\n")
  cat("    - Avoids trivial relationships\n\n")
  
  cat("  Criterion 2: p < 0.05\n")
  cat("    - Ensures statistical significance\n")
  cat("    - Controls Type I error rate\n")
  cat("    - Standard in biological sciences\n\n")
  
  cat("Justification:\n")
  cat("  Combining effect size (R-squared) and statistical significance (p-value)\n")
  cat("  provides more robust assessment than either alone.This approach\n")
  cat("  identifies relationships that are both statistically reliable and\n")
  cat("  practically meaningful.\n\n")
  
  cat("References:\n")
  cat("  Cohen, J.(1994).The earth is round (p < .05).American Psychologist,\n")
  cat("  49(12), 997-1003.\n")
  cat("  DOI:  10.1037/0003-066X.49.12.997\n\n")
  
  cat("  Nakagawa, S., & Cuthill, I.C.(2007).Effect size, confidence interval\n")
  cat("  and statistical significance:  a practical guide for biologists.\n")
  cat("  Biological Reviews, 82(4), 591-605.\n")
  cat("  DOI:  10.1111/j.1469-185X.2007.00027.x\n\n")
  
  cat("=================================================================\n\n")
  
  cat("STEP 9: VISUALIZATION\n")
  cat("-----------------------------------------------------------------\n")
  cat("Objective: Create informative scatter plots with regression lines\n\n")
  
  cat("Plot Features:\n")
  cat("  - Normal data points:  Gray circles\n")
  cat("  - Outliers: Red solid circles (same size)\n")
  cat("  - Regression line: Species-specific color with 95% CI\n")
  cat("  - Gridlines: Dotted for readability\n")
  cat("  - Subtitle annotations: Model type, Adjusted R-squared, p-value,\n")
  cat("    outlier treatment status\n")
  cat("  - Axis limits: Special handling for binary data (0-1)\n\n")
  
  cat("Reference:\n")
  cat("  Tufte, E.R.(2001).The Visual Display of Quantitative Information\n")
  cat("  (2nd ed.).Graphics Press.\n")
  cat("  ISBN: 978-0961392142\n\n")
  
  cat("=================================================================\n\n")
  
  cat("STEP 10: COMPARATIVE ANALYSIS\n")
  cat("-----------------------------------------------------------------\n")
  cat("Objective: Compare results across species and outlier treatments\n\n")
  
  cat("Comparisons Performed:\n")
  cat("  1.Within-species:  WITH vs WITHOUT outliers\n")
  cat("  2.Between-species: S.maderensis vs S.aurita\n")
  cat("  3.Between-methods: Standard regression vs Zero-inflated models\n")
  cat("  4.Relationship-specific: Same variables across groups\n\n")
  
  cat("Metrics Compared:\n")
  cat("  - Number of significant relationships\n")
  cat("  - Change in R-squared and Adjusted R-squared values\n")
  cat("  - Change in model type\n")
  cat("  - Direction and magnitude of effects\n\n")
  
  cat("=================================================================\n\n")
  
  cat("STEP 11: BEST APPROACH DETERMINATION\n")
  cat("-----------------------------------------------------------------\n")
  cat("Objective: Systematically determine optimal analytical approach\n")
  cat("           for each variable pair\n\n")
  
  cat("Four-Step Decision Framework:\n\n")
  
  cat("  Step 1: Outlier Detection Assessment\n")
  cat("    - Evaluate whether outliers exist (>5% threshold)\n")
  cat("    - Use conservative dual-method approach (IQR + MAD)\n\n")
  
  cat("  Step 2: Zero-Inflation Assessment\n")
  cat("    - Compare observed vs expected zeros (Poisson distribution)\n")
  cat("    - Determine if zero-inflated models warranted\n\n")
  
  cat("  Step 3: Outlier Inclusion/Exclusion Decision\n")
  cat("    - Compare model performance WITH vs WITHOUT outliers\n")
  cat("    - Thresholds: delta-R2 > 0.05 AND delta-AIC > 2\n")
  cat("    - Three possible outcomes:\n")
  cat("      * EXCLUDE: Removal improves model significantly\n")
  cat("      * INCLUDE: Retention improves model significantly\n")
  cat("      * KEEP: Minimal difference, retain for transparency\n\n")
  
  cat("  Step 4: Final Model Selection\n")
  cat("    - Compare standard regression vs zero-inflated models\n")
  cat("    - Select based on AIC comparison (delta-AIC > 2)\n\n")
  
  cat("References:\n")
  cat("  Burnham, K.P., & Anderson, D.R.(2004).Multimodel inference:\n")
  cat("  Understanding AIC and BIC in model selection.Sociological Methods\n")
  cat("  & Research, 33(2), 261-304.\n\n")
  
  cat("=================================================================\n\n")
  
  cat("COMPLETE REFERENCE LIST\n")
  cat("-----------------------------------------------------------------\n\n")
  
  cat("Akaike, H.(1974).A new look at the statistical model identification.\n")
  cat("  IEEE Transactions on Automatic Control, 19(6), 716-723.\n\n")
  
  cat("Barnett, V., & Lewis, T.(1994).Outliers in Statistical Data (3rd ed.).\n")
  cat("  John Wiley & Sons.\n\n")
  
  cat("Burnham, K.P., & Anderson, D.R.(2002).Model Selection and Multimodel\n")
  cat("  Inference: A Practical Information-Theoretic Approach (2nd ed.).Springer.\n\n")
  
  cat("Burnham, K.P., & Anderson, D.R.(2004).Multimodel inference:\n")
  cat("  Understanding AIC and BIC in model selection.Sociological Methods\n")
  cat("  & Research, 33(2), 261-304.\n\n")
  
  cat("Cohen, J.(1988).Statistical Power Analysis for the Behavioral Sciences\n")
  cat("  (2nd ed.).Lawrence Erlbaum Associates.\n\n")
  
  cat("Cohen, J.(1994).The earth is round (p < .05).American Psychologist,\n")
  cat("  49(12), 997-1003.\n\n")
  
  cat("Lambert, D.(1992).Zero-inflated Poisson regression, with an application\n")
  cat("  to defects in manufacturing.Technometrics, 34(1), 1-14.\n\n")
  
  cat("Leys, C., Ley, C., Klein, O., Bernard, P., & Licata, L.(2013).Detecting\n")
  cat("  outliers:  Do not use standard deviation around the mean, use absolute\n")
  cat("  deviation around the median.Journal of Experimental Social Psychology,\n")
  cat("  49(4), 764-766.\n\n")
  
  cat("Mullahy, J.(1986).Specification and testing of some modified count data\n")
  cat("  models.Journal of Econometrics, 33(3), 341-365.\n\n")
  
  cat("Nakagawa, S., & Cuthill, I.C.(2007).Effect size, confidence interval and\n")
  cat("  statistical significance: a practical guide for biologists.Biological\n")
  cat("  Reviews, 82(4), 591-605.\n\n")
  
  cat("Rousseeuw, P.J., & Hubert, M.(2011).Robust statistics for outlier\n")
  cat("  detection.Wiley Interdisciplinary Reviews: Data Mining and Knowledge\n")
  cat("  Discovery, 1(1), 73-79.\n\n")
  
  cat("Tufte, E.R.(2001).The Visual Display of Quantitative Information (2nd ed.).\n")
  cat("  Graphics Press.\n\n")
  
  cat("Tukey, J.W.(1977).Exploratory Data Analysis.Addison-Wesley.\n\n")
  
  cat("Zar, J.H.(2010).Biostatistical Analysis (5th ed.).Pearson Prentice Hall.\n\n")
  
  cat("Zeileis, A., Kleiber, C., & Jackman, S.(2008).Regression models for count\n")
  cat("  data in R.Journal of Statistical Software, 27(8), 1-25.\n\n")
  
  cat("Zuur, A.F., Ieno, E.N., & Elphick, C.S.(2010).A protocol for data\n")
  cat("  exploration to avoid common statistical problems.Methods in Ecology\n")
  cat("  and Evolution, 1(1), 3-14.\n\n")
  
  cat("Zuur, A.F., Ieno, E.N., Walker, N.J., Saveliev, A.A., & Smith, G.M.(2009).\n")
  cat("  Mixed Effects Models and Extensions in Ecology with R.Springer.\n\n")
  
  cat("=================================================================\n")
  cat("END OF METHODOLOGY DOCUMENT\n")
  cat("=================================================================\n")
  
  sink()
}

# Call the function to create the methodology document
write_methodology(file.path(out5, "statistical_analysis_methodology.txt"))

cat("Methodology document created: output/Script_5/statistical_analysis_methodology.txt\n")