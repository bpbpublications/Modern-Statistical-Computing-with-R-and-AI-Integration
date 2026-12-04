# ============================================================================
# Chapter 12: R Code - Clean Extraction
# ============================================================================

# Required Libraries
library(ChannelAttribution)
library(caret)
library(forecast)
library(glmnet)
library(pROC)
library(randomForest)
library(tidyverse)
library(tseries)
library(zoo)

# Functions

# Function 1
generate_clinical_summary <- function(performance, high_risk_count, api_key) {
prompt <- sprintf(
"Generate clinical summary for readmission model: AUC=%.3f,
Sensitivity=%.2f%%, %d high-risk patients identified.
Focus on actionable care coordination insights.",
performance$Value[4], performance$Value[2]*100, high_risk_count
)
response <- POST(
"https://api.openai.com/v1/chat/completions",
add_headers(Authorization = paste("Bearer", api_key)),
content_type_json(),
body = list(
model = "gpt-4",
messages = list(
list(role = "system", content = "Clinical data scientist"),
list(role = "user", content = prompt)
),
temperature = 0.3
),
encode = "json"
)
content(response)$choices[[1]]$message$content
}

# Function 2
assess_fairness <- function(model, data, sensitive_var) {
predictions <- predict(model, data)
subgroups <- unique(data[[sensitive_var]])
map_df(subgroups, function(group) {
subset <- data %>% filter(.data[[sensitive_var]] == group)
subset_pred <- predict(model, subset)
cm <- confusionMatrix(subset_pred, subset$readmitted)
tibble(
subgroup = group,
n = nrow(subset),
sensitivity = cm$byClass["Sensitivity"],
specificity = cm$byClass["Specificity"]
)
})
}

# Function 3
generate_adverse_reasons <- function(model, application, feature_names, top_n=4) {
coefficients <- coef(model, s="lambda.min")[-1]
contributions <- abs(coefficients * as.numeric(application))
feature_mapping <- c(
"annual_income" = "Annual income relative to loan amount",
"debt_to_income" = "Debt-to-income ratio",
"credit_history" = "Length of credit history",
"credit_utilization" = "Credit utilization rate",
"num_delinquencies" = "Past payment delinquencies"
)
top_features <- order(contributions, decreasing=TRUE)[1:top_n]
feature_mapping[feature_names[top_features]]
}

# Function 4
compile_compliance_report <- function(model, performance, fairness) {
list(
model_type = "Elastic Net Logistic Regression",
development_date = Sys.Date(),
auc = auc(roc(test_credit$default, test_credit$risk_score)),
fairness_pass = all(fairness$passes_four_fifths),
key_predictors = names(coef(model)[coef(model) != 0])[1:5]
)
}

# Function 5
monitor_model_drift <- function(current_auc, baseline_auc, threshold = 0.05) {
performance_drop <- baseline_auc - current_auc
list(
current_performance = current_auc,
baseline_performance = baseline_auc,
drift_detected = performance_drop > threshold,
drift_magnitude = performance_drop
)
}

# Function 6
generate_journey <- function(converted) {
length <- sample(2:6, 1)
touchpoints <- sample(channels, length, replace=TRUE)
paste(touchpoints, collapse=" > ")
}

# Function 7
generate_marketing_insights <- function(attribution, churn_count, api_key) {
prompt <- sprintf(
"Marketing intelligence summary: Top channel %s with %d conversions.
%d high-risk churn customers identified.
Provide strategic recommendations for marketing optimization.",
attribution$channel_name[1], attribution$total_conversions[1], churn_count
)
response <- POST(
"https://api.openai.com/v1/chat/completions",
add_headers(Authorization = paste("Bearer", api_key)),
content_type_json(),
body = list(
model = "gpt-4",
messages = list(
list(role = "system", content = "Marketing analytics strategist"),
list(role = "user", content = prompt)
),
temperature = 0.4
),
encode = "json"
)
content(response)$choices[[1]]$message$content
}

# Function 8
recommend_campaign <- function(customer_profile) {
if (customer_profile$churned == "Yes" || customer_profile$churn_prob > 0.5) {
list(priority = "Retention", channel = "Email", offer = "Discount")
} else if (customer_profile$segment == "High Value") {
list(priority = "Engagement", channel = "Email", offer = "Exclusive")
} else {
list(priority = "Upsell", channel = "Social", offer = "Product_Rec")
}
}

# Function 9
apply_ethical_filters <- function(customer_list, max_contact_frequency = 2) {
customer_list %>%
filter(
contact_count_30days < max_contact_frequency,
opted_out == FALSE,
vulnerable_segment == FALSE
) %>%
select(customer_id, recommended_offer, channel)
}

# Function 10
generate_climate_brief <- function(findings, api_key) {
prompt <- sprintf(
"Climate policy brief: Temperature warming %.3f degrees C/decade,
CO2 projected %.1f ppm by 2028, Sea level rise %.0f mm by 2100.
Emphasize adaptation and mitigation implications.",
findings$warming_rate, findings$co2_2028, findings$sea_level_rise
)
response <- POST(
"https://api.openai.com/v1/chat/completions",
add_headers(Authorization = paste("Bearer", api_key)),
content_type_json(),
body = list(
model = "gpt-4",
messages = list(
list(role = "system", content = "Climate science communicator"),
list(role = "user", content = prompt)
),
temperature = 0.3
),
encode = "json"
)
content(response)$choices[[1]]$message$content
}

# Function 11
generate_ensemble_projections <- function(data, horizon) {
n_bootstrap <- 100
bootstrap_forecasts <- map_df(1:n_bootstrap, function(i) {
boot_sample <- sample_n(data, nrow(data), replace=TRUE)
boot_ts <- ts(boot_sample$temperature_anomaly, start=c(1974,1), frequency=12)
boot_model <- auto.arima(boot_ts, seasonal=TRUE)
boot_forecast <- forecast(boot_model, h=horizon)
tibble(
iteration = i,
horizon = 1:horizon,
value = as.numeric(boot_forecast$mean)
)
})
bootstrap_forecasts %>%
group_by(horizon) %>%
summarise(
median = median(value),
lower_90 = quantile(value, 0.05),
upper_90 = quantile(value, 0.95),
.groups = "drop"
)
}

# Function 12
create_balanced_climate_message <- function(trend_data, uncertainty_range) {
message_components <- list(
observed_trend = sprintf("%.2f degrees C warming observed",
trend_data$magnitude),
confidence_level = sprintf("%.0f%% confidence", trend_data$confidence * 100),
uncertainty = sprintf("Range: %.2f to %.2f degrees C",
uncertainty_range$lower, uncertainty_range$upper),
actionable_insight = "Immediate mitigation actions recommended"
)
return(message_components)
}

# Function 13
create_clinical_report <- function(model_metrics, predictions, timestamp) {
report <- list(
report_id = paste0("CLN_", format(timestamp, "%Y%m%d_%H%M%S")),
model_version = "v1.2.0",
validation_metrics = model_metrics,
high_risk_count = sum(predictions > 0.7),
report_date = timestamp,
reviewer_required = TRUE
)
saveRDS(report, file = paste0("reports/", report$report_id, ".rds"))
}

# Function 14
log_model_execution <- function(model_name, data_source, results) {
audit_entry <- tibble(
timestamp = Sys.time(),
model_id = model_name,
data_source = data_source,
records_processed = nrow(results),
auc_score = results$auc,
user = Sys.getenv("USER"),
git_commit = system("git rev-parse HEAD", intern = TRUE)
)
write_csv(audit_entry, "audit_log.csv", append = TRUE)
}

# Function 15
generate_tiered_report <- function(climate_results, audience_type) {
report_content <- switch(audience_type,
"policy" = list(
summary = "Executive Summary",
key_findings = climate_results$top_3_findings,
recommendations = climate_results$policy_actions
),
"scientific" = list(
methodology = climate_results$full_methods,
statistical_tests = climate_results$test_results,
raw_data_link = climate_results$data_repository
),
"public" = list(
plain_language = climate_results$simplified_summary,
visual_infographic = climate_results$infographic_path
)
)
return(report_content)
}

# Function 16
apply_differential_privacy <- function(predictions, epsilon = 0.5) {
# Applies Laplace mechanism for differential privacy Formatted: English (US)
# Using normal approximation (for production, consider rmutil::rlaplace) Formatted: Font: Not Italic, English (US)
pmax(0, pmin(1, noisy_predictions)) # Clip to valid probability range Formatted: English (US)
}

# Key Assignments
train_idx <- createDataPartition(clinical_data$readmitted, p=0.75, list=FALSE)
train_data <- clinical_data[train_idx,]
test_data <- clinical_data[-train_idx,]
test_predictions <- predict(rf_model, test_data)
conf_matrix <- confusionMatrix(test_predictions, test_data$readmitted)
predictions <- predict(model, data)
subgroups <- unique(data[[sensitive_var]])
subset <- data %>% filter(.data[[sensitive_var]] == group)
subset_pred <- predict(model, subset)
cm <- confusionMatrix(subset_pred, subset$readmitted)
train_idx <- sample(1:nrow(credit_data), 0.75*nrow(credit_data))
train_credit <- credit_data[train_idx,]
test_credit <- credit_data[-train_idx,]
x_train <- model.matrix(default ~ . - application_id, train_credit)[,-1]
y_train <- train_credit$default
x_test <- model.matrix(default ~ . - application_id, test_credit)[,-1]
credit_pred <- predict(cv_model, x_test, s="lambda.min", type="response")
coefficients <- coef(model, s="lambda.min")[-1]
contributions <- abs(coefficients * as.numeric(application))
top_features <- order(contributions, decreasing=TRUE)[1:top_n]

# End of Chapter 12