# ============================================================================
# Chapter 3: R Code - Clean Extraction
# ============================================================================

# Required Libraries
library(DT)
library(broom)
library(car)
library(corrplot)
library(ggplot2)
library(httr2)
library(jsonlite)
library(knitr)
library(nortest)
library(plotly)
library(tidyverse)

# Functions

# Function 1
check_assumptions_ai <- function(data, response_var, predictors = NULL) {
results <- list()
# Normality assessment
shapiro_result <- shapiro.test(data[[response_var]])
ks_result <- ks.test(data[[response_var]], "pnorm",
mean = mean(data[[response_var]]),
sd = sd(data[[response_var]]))
# Compile assumption check results
assumption_summary <- paste(
"Normality Tests:",
paste("Shapiro-Wilk p-value:", round(shapiro_result$p.value, 4)),
paste("Kolmogorov-Smirnov p-value:", round(ks_result$p.value, 4)),
sep = "\n"
)
# AI interpretation request
interpretation_prompt <- paste(
"Interpret these statistical assumption test results:",
assumption_summary,
"Provide practical recommendations for the analysis."
)
# Store results for AI processing
results$tests <- list(shapiro = shapiro_result, ks = ks_result)
results$interpretation <- interpretation_prompt
return(results)
}

# Function 2
interpret_results_ai <- function(model_output, context_info = NULL) {
# Extract key statistical information
model_summary <- summary(model_output)
coefficients <- tidy(model_output)
model_stats <- glance(model_output)
# Prepare interpretation context
interpretation_context <- paste(
"Statistical Model Results Summary:",
paste("R-squared:", round(model_stats$r.squared, 4)),
paste("F-statistic:", round(model_stats$statistic, 4)),
paste("p-value:", format(model_stats$p.value, scientific = TRUE)),
"",
"Coefficient Results:",
paste(coefficients$term, "estimate:", round(coefficients$estimate, 4),
"p-value:", round(coefficients$p.value, 4), collapse = "\n"),
sep = "\n"
)
# Add context if provided
if (!is.null(context_info)) {
interpretation_context <- paste(interpretation_context,
"\nAnalysis Context:", context_info)
}
# Request comprehensive interpretation
interpretation_prompt <- paste(
interpretation_context,
"\nProvide a comprehensive interpretation including:",
"1. Overall model significance and fit quality",
"2. Individual coefficient interpretations",
"3. Practical significance assessment",
"4. Limitations and considerations",
"5. Recommendations for further analysis"
)
return(list(
summary = interpretation_context,
prompt = interpretation_prompt,
coefficients = coefficients,
model_stats = model_stats
))
}

# Function 3
create_interactive_analysis <- function(data, x_var, y_var, group_var = NULL) {
# Create base interactive scatter plot
interactive_plot <- plot_ly(data,
x = ~get(x_var),
y = ~get(y_var),
type = 'scatter',
mode = 'markers',
marker = list(size = 8, opacity = 0.7)) %>%
layout(
title = paste("Interactive Analysis:", y_var, "vs", x_var),
xaxis = list(title = x_var),
yaxis = list(title = y_var),
hovermode = 'closest'
)
# Add grouping if specified
if (!is.null(group_var)) {
interactive_plot <- plot_ly(data,
x = ~get(x_var),
y = ~get(y_var),
color = ~get(group_var),
type = 'scatter',
mode = 'markers',
marker = list(size = 8)) %>%
layout(
title = paste("Interactive Analysis:", y_var, "vs", x_var, "by",
group_var),
xaxis = list(title = x_var),
yaxis = list(title = y_var)
)
}
# Add regression line
model_fit <- lm(formula(paste(y_var, "~", x_var)), data = data)
x_range <- seq(min(data[[x_var]], na.rm = TRUE),
max(data[[x_var]], na.rm = TRUE),
length.out = 100)
y_pred <- predict(model_fit, newdata = data.frame(setNames(list(x_range),
x_var)))
interactive_plot <- interactive_plot %>%
add_trace(x = x_range, y = y_pred,
type = 'scatter', mode = 'lines',
name = 'Regression Line',
line = list(color = 'red', width = 2))
# Create companion distribution plots
x_dist <- plot_ly(x = ~get(x_var), data = data, type = "histogram",
name = paste("Distribution of", x_var)) %>%
layout(xaxis = list(title = x_var),
yaxis = list(title = "Frequency"))
y_dist <- plot_ly(y = ~get(y_var), data = data, type = "box",
name = paste("Distribution of", y_var)) %>%
layout(yaxis = list(title = y_var))
# Combine plots into dashboard
dashboard <- subplot(
list(x_dist, interactive_plot, y_dist),
nrows = 2, ncols = 2,
subplot_titles = c(paste(x_var, "Distribution"),
"Relationship Plot",
paste(y_var, "Distribution")),
heights = c(0.3, 0.7),
widths = c(0.7, 0.3)
) %>%
layout(title = "Interactive Statistical Dashboard",
showlegend = FALSE)
return(list(
main_plot = interactive_plot,
dashboard = dashboard,
model_summary = summary(model_fit)
))
}

# Function 4
summarize_statistical_insights <- function(analysis_list, data_context = NULL) {
# Initialize summary components
summary_components <- list()
# Process multiple analyses
key_findings <- list()
for (i in seq_along(analysis_list)) {
analysis <- analysis_list[[i]]
analysis_name <- names(analysis_list)[i]
if ("lm" %in% class(analysis)) {
model_summary <- summary(analysis)
significant_vars <- tidy(analysis) %>%
filter(p.value < 0.05, term != "(Intercept)")
key_findings[[analysis_name]] <- list(
r_squared = model_summary$r.squared,
significant_predictors = nrow(significant_vars),
overall_significance = model_summary$fstatistic[1] > qf(0.95,
model_summary$fstatistic[2], model_summary$fstatistic[3]),
effect_sizes = significant_vars$estimate
)
}
}
# Generate executive summary
summary_components$executive <- paste(
"## Executive Summary of Statistical Analyses",
"",
paste("A comprehensive statistical analysis was conducted examining",
length(analysis_list), "different analytical approaches."),
"",
"### Key Findings Across Analyses:",
paste("- Average variance explained:",
round(mean(sapply(key_findings, function(x) x$r_squared)), 3)),
paste("- Number of analyses with significant overall models:",
sum(sapply(key_findings, function(x) x$overall_significance))),
paste("- Total significant predictors identified:",
sum(sapply(key_findings, function(x) x$significant_predictors))),
sep = "\n"
)
# Generate detailed findings
summary_components$detailed <- paste(
"## Detailed Analysis Results",
"",
paste(sapply(names(key_findings), function(name) {
findings <- key_findings[[name]]
paste(
paste("### Analysis:", name),
paste("- Model performance: R² =", round(findings$r_squared, 4)),
paste("- Significant predictors:", findings$significant_predictors),
paste("- Overall model significance:",
ifelse(findings$overall_significance, "Yes", "No")),
""
)
}), collapse = "\n"),
sep = "\n"
)
# Generate recommendations
avg_performance <- mean(sapply(key_findings, function(x) x$r_squared))
significant_models <- sum(sapply(key_findings, function(x)
x$overall_significance))
summary_components$recommendations <- paste(
"## Recommendations and Next Steps",
"",
if (avg_performance > 0.5) {
} else if (avg_performance > 0.3) {
} else {
},
"",
if (significant_models == length(analysis_list)) {
} else if (significant_models > 0) {
} else {
},
"",
"3. Consider validation with independent datasets to confirm findings.",
"4. Explore additional variables that might enhance model performance.",
"5. Investigate potential non-linear relationships if appropriate.",
sep = "\n"
)
# Combine comprehensive summary
complete_summary <- paste(
summary_components$executive,
"",
summary_components$detailed,
"",
summary_components$recommendations,
"",
paste("**Summary Generated:** ", Sys.Date()),
sep = "\n"
)
return(list(
complete_summary = complete_summary,
components = summary_components,
key_findings = key_findings
))
}

# Key Assignments
openai_api_key <- Sys.getenv("OPENAI_API_KEY")
base_url <- "https://api.openai.com/v1"
results <- list()
shapiro_result <- shapiro.test(data[[response_var]])
assumption_results <- check_assumptions_ai(sample_data, "response")
model_summary <- summary(model_output)
coefficients <- tidy(model_output)
model_stats <- glance(model_output)
example_model <- lm(response ~ predictor1 + predictor2, data = sample_data)
recommendations <- list()
x_type <- class(data[[x_var]])[1]
x_unique <- length(unique(data[[x_var]]))
n_obs <- nrow(data)
y_type <- class(data[[y_var]])[1]
viz_rec <- recommend_visualization(data, x_var, y_var)
plot_type <- viz_rec$recommendations$primary
base_plot <- ggplot(data, aes(x = .data[[x_var]]))
plot <- base_plot +
correlation <- cor(data[[x_var]], data[[y_var]], use = "complete.obs")

# End of Chapter 3