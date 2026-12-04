# ============================================================================
# Chapter 5: R Code - Clean Extraction
# ============================================================================

# Functions

# Function 1
dataset_summary <- function(data) {
cat("Dataset Information:\n")
cat("Observations:", nrow(data), "\n")
cat("Variables:", ncol(data), "\n")
cat("\nVariable Types:\n")
print(sapply(data, class))
cat("\nMissing Values:\n")
print(colSums(is.na(data)))
}

# Function 2
create_analysis_context <- function(data, outcome, predictors) {
context <- list(
sample_size = nrow(data),
outcome_type = class(data[[outcome]]),
predictor_count = length(predictors),
data_summary = summary(data[, c(outcome, predictors)])
)
return(context)
}

# Function 3
generate_eda_prompt <- function(dataset_name, variables) {
prompt <- paste0(
"Perform exploratory analysis on ", dataset_name,
" focusing on: ", paste(variables, collapse=", "),
". Include distribution assessment, outliers, and correlations."
)
return(prompt)
}

# Function 4
quick_eda <- function(data, vars) {
for(v in vars) {
cat("\n--- Analysis for", v, "---\n")
print(summary(data[[v]]))
if(is.numeric(data[[v]])) {
cat("SD:", sd(data[[v]], na.rm=TRUE), "\n")
}
}
}

# Function 5
check_normality <- function(v, label) {
if (length(v) >= 3 && length(v) <= 5000) {
sw <- shapiro.test(v)
cat("Normality (", label, ") Shapiro-Wilk p =",
round(sw$p.value, 4),
ifelse(sw$p.value < alpha, " [Non-normal]", " [Normal]"), "\n")
return(sw$p.value >= alpha)
}
cat("Normality check skipped for", label, "(n out of range)\n")
return(TRUE)
}

# Function 6
build_hierarchical_prompt <- function(objective, data_desc, constraints) {
prompt_parts <- c(
paste("PRIMARY OBJECTIVE:", objective),
paste("DATA:", data_desc),
paste("CONSTRAINTS:", paste(constraints, collapse="; "))
)
return(paste(prompt_parts, collapse="\n"))
}

# Function 7
assess_distribution <- function(x, var_name) {
if (!is.numeric(x)) stop("'x' must be a numeric vector.")
cat("\n=== Distribution Assessment:", var_name, "===\n")
# Remove missing values once; reuse the clean vector throughout
x_clean <- x[!is.na(x)]
n_total <- length(x)
n_missing <- n_total - length(x_clean)
if (n_missing > 0)
cat("Note:", n_missing, "missing value(s) excluded from", n_total, "total.\n")
if (length(x_clean) == 0) {
cat("No non-missing values available. Cannot compute statistics.\n")
return(invisible(NULL))
}
stats <- c(
Mean = mean(x_clean),
Median = median(x_clean),
SD = sd(x_clean),
Skewness = moments::skewness(x_clean)
)
print(round(stats, 3))
# Normality test: Shapiro-Wilk requires 3 <= n <= 5000
n <- length(x_clean)
if (n < 3) {
cat("Normality test skipped: need at least 3 non-missing values (have", n,
").\n")
} else if (n > 5000) {
cat("Normality test skipped: Shapiro-Wilk is not reliable for n >", 5000,
"(have", n, "). Consider a KS or Anderson-Darling test.\n")
} else { Deleted: # Distribution assessment function¶
shapiro_p <- shapiro.test(x_clean)$p.value
cat("\n=== Distribution Assessment:", var_name,
# Example print(round(stats, 3))¶
assess_distribution(mtcars$mpg, "Miles per Gallon") # Normality test¶

# Function 8
# --- Input validation ---
# --- Align on complete cases so cor() and lm() use identical rows ---
# --- Correlation ---
# --- Simple linear model (fitted on the same complete cases) ---

# Function 9
)
for (rhs in predictors_list) {
formula_str <- paste(outcome, "~", rhs)
model <- lm(as.formula(formula_str), data = data)
results <- rbind(results, data.frame(
Model = formula_str,
AIC = AIC(model),
BIC = BIC(model),
R_squared = summary(model)$r.squared,
stringsAsFactors = FALSE
))
}
return(results)
}

# Function 10

# Function 11
kfold_cv <- function(data, formula_str, k = 5, seed = 42) {
if (!is.data.frame(data))
stop("'data' must be a data frame.")
if (k < 2 || k > nrow(data))
stop("'k' must be between 2 and nrow(data).")
set.seed(seed)
n <- nrow(data)
folds <- sample(rep(seq_len(k), length.out = n)) # balanced fold labels
rmse_per_fold <- numeric(k)
for (fold in seq_len(k)) {
train <- data[folds != fold, , drop = FALSE]
test <- data[folds == fold, , drop = FALSE]
model <- lm(as.formula(formula_str), data = train)
preds <- predict(model, newdata = test)
actuals <- test[[all.vars(as.formula(formula_str))[1]]] # response
variable
rmse_per_fold[fold] <- sqrt(mean((actuals - preds)^2))
}
results <- data.frame(Fold = seq_len(k), RMSE = round(rmse_per_fold, 4))
cat("=== ", k, "-Fold Cross-Validation: ", formula_str, " ===\n", sep = "")
print(results)
cat("CV-RMSE (mean across folds):", round(mean(rmse_per_fold), 4), "\n")
return(invisible(results))
}

# Function 12
interpret_regression <- function(model, predictor_name) {
coef_summary <- summary(model)$coefficients
predictor_coef <- coef_summary[predictor_name, ]
cat("Interpretation for", predictor_name, ":\n")
cat("Coefficient:", round(predictor_coef[1], 3), "\n")
cat("Standard Error:", round(predictor_coef[2], 3), "\n")
cat("p-value:", format.pval(predictor_coef[4]), "\n\n")
if(predictor_coef[4] < 0.05) {
cat("Statistically significant relationship detected\n")
} else {
cat("No statistically significant relationship detected\n")
}
}

# Function 13
calculate_effect_sizes <- function(model) {
cat("=== Model Fit Metrics ===\n\n")
# R-squared: proportion of variance explained by the model overall
s <- summary(model)
cat("R-squared :", round(s$r.squared, 3), "\n")
cat("Adjusted R-squared:", round(s$adj.r.squared, 3),
" (penalises for number of predictors)\n\n")
# Standardized coefficients: predictor-level effect-size measures
cat("=== Standardized Coefficients (beta weights) ===\n\n")
if (!requireNamespace("lm.beta", quietly = TRUE))
# R-squared¶
print(round(coef(std_coef), 3))
} # Standardized coefficients¶

# Function 14
# Input validation
if(!is.numeric(x)) {
}
if(trim_pct < 0 || trim_pct >= 0.5) {
}
# Handle missing values
x <- x[!is.na(x)]
}
# Calculate
return(mean(x, trim=trim_pct))

# Function 15
validate_dataset <- function(data, required_cols, numeric_cols) {
errors <- character()
warnings <- character()
# Check required columns
missing_cols <- setdiff(required_cols, names(data))
if(length(missing_cols) > 0) {
}
# Check numeric columns
for(col in numeric_cols) {
if(col %in% names(data) && !is.numeric(data[[col]])) {
}
}
# Check for missing values
na_counts <- colSums(is.na(data))
high_na <- names(na_counts[na_counts > nrow(data) * 0.5])
if(length(high_na) > 0) {
}
return(list(errors=errors, warnings=warnings))
}

# Function 16
