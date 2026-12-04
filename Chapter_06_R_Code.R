# ============================================================================
# Chapter 6: R Code - Clean Extraction
# ============================================================================

# Required Libraries
library(GGally)
library(MASS)
library(broom)
library(car)
library(caret)
library(ggplot2)
library(glmnet)
library(httr2)
library(jsonlite)
library(leaps)
library(lmtest)
library(patchwork)
library(plotly)
library(sandwich)
library(tidyverse)

# Functions

# Function 1
automated_diagnostics <- function(model, data) {
diagnostics <- data.frame(
fitted = fitted(model),
residuals = residuals(model),
std_residuals = rstandard(model),
studentized = rstudent(model),
cooks_d = cooks.distance(model),
leverage = hatvalues(model),
dffits = dffits(model)
)
high_leverage <- which(diagnostics$leverage > 2 * length(coef(model)) /
nrow(data))
influential <- which(diagnostics$cooks_d > 4 / nrow(data))
outliers <- which(abs(diagnostics$studentized) > 3)
bp_test <- bptest(model)
dw_test <- dwtest(model)
# Shapiro-Wilk is only valid for 3 <= n <= 5000; at large n it is
# essentially always significant regardless of practical departures.
resid_vec <- residuals(model)
n_resid <- length(resid_vec)
if (n_resid >= 3 && n_resid <= 5000) {
norm_p <- shapiro.test(resid_vec)$p.value
norm_note <- if (n_resid > 50)
"Shapiro-Wilk p-value; n > 50 so inspect Q-Q plot alongside."
else
"Shapiro-Wilk p-value."
} else {
norm_p <- NA
norm_note <- sprintf("Shapiro-Wilk skipped (n = %d; valid range 3-5000). Use
Q-Q plot.", n_resid)
}
report <- list(
high_leverage_cases = high_leverage,
influential_cases = influential,
outlier_cases = outliers,
heteroscedasticity_p = bp_test$p.value,
autocorrelation_p = dw_test$p.value,
normality_p = norm_p,
normality_note = norm_note,
n_problems = length(unique(c(high_leverage, influential, outliers)))
)
interpretation_prompt <- paste(
"Interpret these regression diagnostics:",
sprintf("\n- High leverage points: %d cases", length(high_leverage)),
sprintf("\n- Influential observations: %d cases", length(influential)),
sprintf("\n- Outliers: %d cases", length(outliers)),
sprintf("\n- Heteroscedasticity test p-value: %.4f", bp_test$p.value),
sprintf("\n- Autocorrelation test p-value: %.4f", dw_test$p.value),
sprintf("\n- Normality test: %s",
if (is.na(norm_p)) norm_note else sprintf("p = %.4f (%s)", norm_p,
norm_note)),
"\n\nProvide assessment of model adequacy and specific recommendations."
)
list(diagnostics = diagnostics, summary = report,
interpretation_prompt = interpretation_prompt)
}

# Function 2
smart_feature_engineer <- function(data, response_var, predictors) {
stopifnot(
is.data.frame(data),
is.character(response_var), response_var %in% names(data),
is.character(predictors), length(predictors) >= 1,
all(predictors %in% names(data))
)
# Drop non-numeric predictors with an explicit warning
is_num <- sapply(predictors, function(v) is.numeric(data[[v]]))
dropped <- predictors[!is_num]
predictors <- predictors[is_num]
if (length(dropped) > 0)
warning("smart_feature_engineer: non-numeric predictor(s) dropped: ",
paste(dropped, collapse = ", "),
". Skewness and range heuristics require numeric columns.")
if (length(predictors) == 0)
stop("No numeric predictors remain after removing non-numeric columns.")
# Analyze variable distributions (numeric predictors only)
var_analysis <- lapply(predictors, function(var) {
values <- data[[var]]
list(
variable = var,
skewness = e1071::skewness(values, na.rm = TRUE),
range = range(values, na.rm = TRUE),
unique_values = length(unique(na.omit(values)))
)
})
# Transformation heuristics
transformation_candidates <- sapply(var_analysis, function(v) {
if (abs(v$skewness) > 1) return("log or sqrt transformation for skewness")
if (v$range[1] > 0) return("polynomial terms possible")
return("standard form appropriate")
})
# Pairwise interaction candidates
interaction_pairs <- combn(predictors, 2, simplify = FALSE)
# AI prompt — skewness formatted safely (all predictors numeric at this point)
feature_prompt <- paste(
"Suggest feature engineering strategies for regression model:",
"\nResponse:", response_var,
"\nPredictors (numeric only):", paste(predictors, collapse = ", "),
if (length(dropped) > 0)
sprintf("\nDropped (non-numeric): %s", paste(dropped, collapse = ", "))
else "",
"\n\nVariable Characteristics:",
paste(mapply(function(v, t)
sprintf("%s: %s (skewness: %.2f, min: %.3g)", v, t,
var_analysis[[match(v, predictors)]]$skewness,
var_analysis[[match(v, predictors)]]$range[1]),
predictors, transformation_candidates), collapse = "\n"),
"\n\nRecommend specific transformations, interactions,",
"or derived features that could improve model performance.",
"Consider both statistical properties and potential domain relationships."
)
list(analysis = var_analysis, transformations = transformation_candidates,
interaction_candidates = interaction_pairs, prompt = feature_prompt)
}

# Function 3
detect_interactions_ai <- function(model, data, predictors, max_order = 2) {
# Test all two-way interactions
interaction_tests <- list()
interaction_pairs <- combn(predictors, 2, simplify = FALSE)
for (pair in interaction_pairs) {
interaction_term <- paste(pair, collapse = " * ")
formula_with_int <- update(formula(model),
paste(". ~ . +", interaction_term))
model_with_int <- lm(formula_with_int, data = data)
# Compare models
anova_result <- anova(model, model_with_int)
interaction_tests[[interaction_term]] <- list(
f_statistic = anova_result$F[2],
p_value = anova_result$`Pr(>F)`[2],
r2_change = summary(model_with_int)$r.squared -
summary(model)$r.squared
)
}
# Identify significant interactions
significant_interactions <- Filter(function(x)
!is.na(x$p_value) && x$p_value < 0.05, interaction_tests)
# Generate interpretation prompt
if (length(significant_interactions) > 0) {
interaction_summary <- sapply(names(significant_interactions),
function(name) {
sprintf("%s: F=%.2f, p=%.4f, R² change=%.4f",
name,
significant_interactions[[name]]$f_statistic,
significant_interactions[[name]]$p_value,
significant_interactions[[name]]$r2_change)
})
interpretation_prompt <- paste(
"Interpret these significant interaction effects:",
paste(interaction_summary, collapse = "\n"),
"\n\nExplain what these interactions mean substantively",
"and provide guidance for interpretation and visualization."
)
} else {
interpretation_prompt <- "No significant interactions detected."
}
return(list(
all_tests = interaction_tests,
significant = significant_interactions,
prompt = interpretation_prompt
))
}

# Function 4
check_and_remediate_assumptions <- function(model) {
resid_vec <- residuals(model)
n_resid <- length(resid_vec)
# Linearity — Ramsey RESET test (lmtest); tests for omitted polynomial terms
reset_result <- resettest(model, power = 2:3, type = "fitted")
linearity_ok <- reset_result$p.value > 0.05
# Normality — Shapiro-Wilk guarded by valid sample-size range
if (n_resid >= 3 && n_resid <= 5000) {
shapiro_result <- shapiro.test(resid_vec)
norm_p <- shapiro_result$p.value
norm_note <- if (n_resid > 50) " (n > 50: also inspect Q-Q plot)" else ""
} else {
shapiro_result <- list(p.value = NA, method = "Shapiro-Wilk skipped")
norm_p <- NA
norm_note <- sprintf(" (Shapiro-Wilk skipped, n = %d; use Q-Q plot)",
n_resid)
}
normality_ok <- !is.na(norm_p) && norm_p > 0.05
# Homoscedasticity — Breusch-Pagan
bp_result <- bptest(model)
homosc_ok <- bp_result$p.value > 0.05
# Independence — Durbin-Watson
dw_result <- dwtest(model)
indep_ok <- dw_result$p.value > 0.05
assumptions_status <- list(
linearity = ifelse(linearity_ok, "satisfied", "violated"),
normality = ifelse(normality_ok, "satisfied",
if (is.na(norm_p)) "untested" else "violated"),
homoscedasticity = ifelse(homosc_ok, "satisfied", "violated"),
independence = ifelse(indep_ok, "satisfied", "violated")
)
# Remediation: HC3 robust inference shown as a full coeftest() table
robust_inference <- NULL
if (!homosc_ok) {
robust_inference <- coeftest(model, vcov = vcovHC(model, type = "HC3"))
ols_se <- sqrt(diag(vcov(model)))
robust_se <- sqrt(diag(vcovHC(model, type = "HC3")))
se_change <- round((robust_se / ols_se - 1) * 100, 1)
remediation_detail <- paste(
"\nHC3 robust SEs applied. SE change vs OLS (%):",
paste(sprintf(" %s: %+.1f%%", names(se_change), se_change),
collapse = "\n")
)
} else {
remediation_detail <- ""
}
remediation_needed <- any(unlist(assumptions_status) %in%
c("violated", "untested"))
remediation_prompt <- if (remediation_needed) paste(
"Assumption check results:",
sprintf("\n- Linearity (RESET): %s (p=%.4f)",
assumptions_status$linearity, reset_result$p.value),
sprintf("\n- Normality (Shapiro-Wilk): %s%s",
assumptions_status$normality, norm_note),
sprintf("\n- Homoscedasticity (BP): %s (p=%.4f)",
assumptions_status$homoscedasticity, bp_result$p.value),
sprintf("\n- Independence (D-W): %s (p=%.4f)",
assumptions_status$independence, dw_result$p.value),
remediation_detail,
"\n\nRecommend specific remediation strategies such as:",
"transformations, robust standard errors, weighted least squares,",
"or alternative modeling approaches."
) else "All assumptions satisfied. No remediation needed."
list(
assumptions = assumptions_status,
tests = list(reset = reset_result,
shapiro = shapiro_result,
bp = bp_result,
dw = dw_result),
robust_inference = robust_inference, # coeftest table; NULL if not needed
remediation_prompt = remediation_prompt
)
}

# Function 5
interpret_coefficients_ai <- function(model, data, context = NULL) {
# Extract coefficient information
coef_summary <- tidy(model, conf.int = TRUE)
# Calculate standardized coefficients for comparison
predictors <- attr(terms(model), "term.labels")
standardized_data <- as.data.frame(scale(data[, c(all.vars(formula(model)))]))
std_model <- lm(formula(model), data = standardized_data)
std_coefs <- coef(std_model)[-1] # Remove intercept
# Prepare interpretation prompt
coef_descriptions <- sapply(1:nrow(coef_summary[-1,]), function(i) {
row <- coef_summary[i + 1, ]
sprintf(
"%s: coefficient=%.4f, SE=%.4f, p=%.4f, CI=[%.4f, %.4f], standardized=%.4f",
row$term, row$estimate, row$std.error, row$p.value,
row$conf.low, row$conf.high,
std_coefs[i]
)
})
interpretation_prompt <- paste(
"Interpret these regression coefficients in practical terms:",
paste(coef_descriptions, collapse = "\n"),
if (!is.null(context)) paste("\n\nContext:", context),
"\n\nProvide clear explanations of what each coefficient means,",
"discuss practical significance, compare relative importance,",
"and explain any notable findings or unexpected results."
)
return(list(
summary = coef_summary,
standardized = std_coefs,
prompt = interpretation_prompt
))
}

# Function 6
smart_outlier_detection <- function(model, data, response_var) {
# Compute comprehensive diagnostic measures
diagnostics <- data.frame(
observation = 1:nrow(data),
fitted = fitted(model),
residual = residuals(model),
std_residual = rstandard(model),
studentized = rstudent(model),
cooks_d = cooks.distance(model),
leverage = hatvalues(model),
dffits = dffits(model),
dfbetas = dfbetas(model)[, 1] # For first predictor
)
# Define thresholds
n <- nrow(data)
p <- length(coef(model))
thresholds <- list(
high_leverage = 2 * p / n,
influential_cooks = 4 / n,
outlier_studentized = 3,
large_dffits = 2 * sqrt(p / n)
)
# Classify observations
diagnostics$is_outlier <- abs(diagnostics$studentized) >
thresholds$outlier_studentized
diagnostics$is_influential <- diagnostics$cooks_d >
thresholds$influential_cooks
diagnostics$high_leverage <- diagnostics$leverage >
thresholds$high_leverage
# Identify problematic cases
problematic <- diagnostics[diagnostics$is_influential |
(diagnostics$is_outlier & diagnostics$high_leverage),
]
# Generate analysis prompt
if (nrow(problematic) > 0) {
case_summaries <- apply(problematic, 1, function(row) {
sprintf("Obs %s: Cook's D=%.4f, Leverage=%.4f, Studentized Res=%.2f",
row["observation"], as.numeric(row["cooks_d"]),
as.numeric(row["leverage"]), as.numeric(row["studentized"]))
})
outlier_prompt <- paste(
sprintf("Detected %d potentially problematic observations:",
nrow(problematic)),
paste(case_summaries, collapse = "\n"),
"\n\nRecommend whether these cases should be:",
"1) Investigated for data errors",
"2) Analyzed separately",
"3) Retained with robust methods",
"4) Excluded with justification",
"\nProvide reasoning for each recommendation."
)
} else {
outlier_prompt <- "No problematic outliers or influential cases detected."
}
return(list(
diagnostics = diagnostics,
problematic_cases = problematic,
thresholds = thresholds,
prompt = outlier_prompt
))
}

# Key Assignments
openai_key <- Sys.getenv("OPENAI_API_KEY")
api_endpoint <- "https://api.openai.com/v1/chat/completions"
all_vars <- c(response_var, candidate_vars)
numeric_vars <- candidate_vars[var_types == "numeric"]
model_data <- data[complete.cases(data[all_vars]), all_vars, drop = FALSE]
n_dropped <- nrow(data) - nrow(model_data)
cor_use <- if (na_strategy == "pairwise") "pairwise.complete.obs" else
response_cors <- setNames(rep(NA_real_, length(candidate_vars)), candidate_vars)
raw_vif <- vif(full_model)
vif_values <- if (is.matrix(raw_vif))
demo_data <- mtcars
influential <- which(diagnostics$cooks_d > 4 / nrow(data))
outliers <- which(abs(diagnostics$studentized) > 3)
bp_test <- bptest(model)
dw_test <- dwtest(model)
resid_vec <- residuals(model)
n_resid <- length(resid_vec)
norm_p <- shapiro.test(resid_vec)$p.value
norm_note <- if (n_resid > 50)
norm_p <- NA

# End of Chapter 6