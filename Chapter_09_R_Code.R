# ============================================================================
# Chapter 9: R Code - Clean Extraction
# ============================================================================

# Required Libraries
library(boot)
library(doParallel)
library(dplyr)
library(ggplot2)
library(httr)
library(jsonlite)
library(parallel)

# Functions

# Function 1
run_intelligent_bootstrap <- function(observations, stat_function, openai_key) {
# Get configuration from AI
config <- get_intelligent_bootstrap_config(observations, "median", openai_key)
# Run bootstrap procedure
bootstrap_output <- boot(
data = observations,
statistic = function(dataset, indices) stat_function(dataset[indices]),
R = config$iterations
)
# Construct confidence interval
interval_estimate <- boot.ci(bootstrap_output, type = "bca")
list(
boot_results = bootstrap_output,
conf_interval = interval_estimate,
ai_config = config
)
}

# Function 2
plot_bootstrap_distribution <- function(boot_result) {
boot_df <- data.frame(statistic = boot_result$boot_results$t)
ci_bounds <- boot_result$conf_interval$bca[4:5]
original_stat <- boot_result$boot_results$t0
ggplot(boot_df, aes(x = statistic)) +
geom_histogram(aes(y = after_stat(density)), bins = 50,
fill = "steelblue", colour = "white", alpha = 0.7) +
geom_density(colour = "navy", linewidth = 0.8) +
geom_vline(xintercept = original_stat, colour = "firebrick",
linetype = "solid", linewidth = 1) +
geom_vline(xintercept = ci_bounds, colour = "darkorange",
linetype = "dashed", linewidth = 0.9) +
annotate("text", x = original_stat, y = Inf,
label = "Original\nstatistic", colour = "firebrick",
vjust = 2, hjust = -0.1, size = 3.5) +
annotate("text", x = ci_bounds[1], y = Inf,
label = "95% CI", colour = "darkorange",
vjust = 2, hjust = 1.2, size = 3.5) +
labs(
title = "Bootstrap Distribution",
subtitle = paste0(
"R = ", boot_result$boot_results$R,
" replicates | BCa 95% CI: [",
round(ci_bounds[1], 3), ", ", round(ci_bounds[2], 3), "]"
),
x = "Bootstrap statistic",
y = "Density"
) +
theme_minimal(base_size = 12)
}

# Function 3
plot_permutation_test <- function(perm_result) {
perm_df <- data.frame(difference = perm_result$perm_dist)
obs <- perm_result$observed_diff
critical <- quantile(abs(perm_result$perm_dist), 0.95)
ggplot(perm_df, aes(x = difference)) +
geom_histogram(
aes(fill = abs(difference) >= critical),
bins = 60, colour = "white", alpha = 0.8
) +
scale_fill_manual(
values = c("FALSE" = "steelblue", "TRUE" = "tomato"),
labels = c("Null region", "Rejection region (5%)"),
name = NULL
) +
geom_vline(xintercept = c(obs, -obs), colour = "firebrick",
linetype = "solid", linewidth = 1) +
annotate("text", x = obs, y = Inf,
label = paste0("Observed\n", round(obs, 3)),
colour = "firebrick", vjust = 2, hjust = -0.1, size = 3.5) +
labs(
title = "Permutation Null Distribution",
subtitle = paste0(
"p-value = ", round(perm_result$p_value, 4),
" | Observed difference = ", round(obs, 3)
),
x = "Permuted mean difference",
y = "Count"
) +
theme_minimal(base_size = 12) +
theme(legend.position = "top")
}

# Function 4
validate_bootstrap_output <- function(boot_obj, original_obs, openai_key) {
verification_results <- list()
# Check iteration sufficiency
verification_results$adequate_iterations <- boot_obj$R >= 1000
# Check for numerical problems
verification_results$no_missing <- !any(is.na(boot_obj$t))
verification_results$all_finite <- all(is.finite(boot_obj$t))
# Assess distribution characteristics
boot_asymmetry <- moments::skewness(boot_obj$t)
verification_results$acceptable_skew <- abs(boot_asymmetry) < 3
# Construct AI validation query
validation_summary <- sprintf(
"Bootstrap validation check:\nIterations: %d\nSkewness: %.2f\nOriginal
statistic: %.3f\nBootstrap mean: %.3f\nBootstrap SD: %.3f\n\nEvaluate validity.",
boot_obj$R, boot_asymmetry,
boot_obj$t0, mean(boot_obj$t), sd(boot_obj$t)
)
# Request AI assessment
api_call <- POST(
url = "https://api.openai.com/v1/chat/completions",
add_headers(Authorization = paste("Bearer", openai_key)),
content_type_json(),
encode = "json",
body = list(
model = "gpt-4",
messages = list(list(role = "user", content = validation_summary))
)
)
ai_assessment <- content(api_call)$choices[[1]]$message$content
list(
checks = verification_results,
passed_all = all(unlist(verification_results)),
ai_assessment = ai_assessment
)
}

# Function 5
recommend_resampling_strategy <- function(dataset, structure_info, openai_key) {
# Extract data characteristics
data_properties <- list(
n_records = nrow(dataset),
has_temporal = "timestamp" %in% colnames(dataset),
has_spatial = all(c("lon", "lat") %in% colnames(dataset)),
has_clusters = "cluster" %in% colnames(dataset)
)
# Assess autocorrelation if temporal
if (data_properties$has_temporal) {
acf_analysis <- acf(dataset$value, plot = FALSE)
data_properties$max_autocorr <- max(abs(acf_analysis$acf[-1]))
}
# Construct AI query
strategy_query <- sprintf(
"Dataset properties:\nObservations: %d\nTemporal structure: %s\nSpatial
structure: %s\nClustered data: %s\n\nRecommend optimal resampling strategy with
rationale.",
data_properties$n_records,
data_properties$has_temporal,
data_properties$has_spatial,
data_properties$has_clusters
)
# Query AI service
api_response <- POST(
url = "https://api.openai.com/v1/chat/completions",
add_headers(Authorization = paste("Bearer", openai_key)),
content_type_json(),
encode = "json",
body = list(
model = "gpt-4",
messages = list(list(role = "user", content = strategy_query)),
temperature = 0.2
)
)
strategy_recommendation <- content(api_response)$choices[[1]]$message$content
list(
properties = data_properties,
recommendation = strategy_recommendation
)
}

# Function 6
plot_interval_comparison <- function(interval_result) {
# Helper to extract [lower, upper] for each method
extract_ci <- function(ci_obj, method) {
if (length(ci_obj) == 1 && is.na(ci_obj[[1]])) return(NULL)
bounds <- switch(method,
norm = ci_obj$normal[2:3],
basic = ci_obj$basic[4:5],
perc = ci_obj$percent[4:5],
bca = ci_obj$bca[4:5]
)
data.frame(method = toupper(method),
lower = bounds[1],
upper = bounds[2])
}
ci_df <- bind_rows(
extract_ci(interval_result$intervals$norm, "norm"),
extract_ci(interval_result$intervals$basic, "basic"),
extract_ci(interval_result$intervals$perc, "perc"),
extract_ci(interval_result$intervals$bca, "bca")
) |>
mutate(method = factor(method, levels = c("NORM", "BASIC", "PERC", "BCA")))
point_est <- interval_result$bootstrap_output$t0
ggplot(ci_df, aes(y = method,
x = (lower + upper) / 2,
xmin = lower,
xmax = upper)) +
geom_linerange(linewidth = 3, colour = "steelblue", alpha = 0.7) +
geom_point(size = 4, colour = "navy") +
geom_vline(xintercept = point_est, colour = "firebrick",
linetype = "dashed", linewidth = 0.8) +
annotate("text", x = point_est, y = Inf,
label = "Point\nestimate", colour = "firebrick",
vjust = 1.8, hjust = -0.1, size = 3.5) +
labs(
title = "Bootstrap Confidence Interval Comparison",
subtitle = "Centre dot = interval midpoint | Dashed line = original
statistic",
x = "Statistic value",
y = "Method"
) +
theme_minimal(base_size = 12)
}

# Key Assignments
data_size <- length(observations)
ai_output <- content(api_response)$choices[[1]]$message$content
config <- get_intelligent_bootstrap_config(observations, "median", openai_key)
interval_estimate <- boot.ci(bootstrap_output, type = "bca")
boot_df <- data.frame(statistic = boot_result$boot_results$t)
ci_bounds <- boot_result$conf_interval$bca[4:5]
original_stat <- boot_result$boot_results$t0
obs_difference <- mean(sample_a) - mean(sample_b)
pooled_samples <- c(sample_a, sample_b)
size_a <- length(sample_a)
total_size <- length(pooled_samples)
shuffled_indices <- sample(total_size)
p_val <- mean(abs(perm_differences) >= abs(obs_difference))
ai_interpretation <- content(api_call)$choices[[1]]$message$content
perm_df <- data.frame(difference = perm_result$perm_dist)
obs <- perm_result$observed_diff
critical <- quantile(abs(perm_result$perm_dist), 0.95)
design_advice <- content(api_response)$choices[[1]]$message$content
running_mean <- mean(current_samples)
std_error <- sd(current_samples) / sqrt(length(current_samples))

# End of Chapter 9