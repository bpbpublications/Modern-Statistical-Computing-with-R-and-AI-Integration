# ============================================================================
# Chapter 8: R Code - Clean Extraction
# ============================================================================

# Required Libraries
library(caret)
library(httr)
library(jsonlite)
library(tidyverse)

# Functions

# Function 1
AutomatedMLPipeline <- function(data, target_var, api_key) {
dataset_profile <- list(
n_rows = nrow(data), n_cols = ncol(data),
target_type = class(data[[target_var]]),
missing_pct = mean(is.na(data)) * 100
)
prompt <- sprintf(
dataset_profile$n_rows, dataset_profile$n_cols, dataset_profile$target_type
)
response <- POST(
url = "https://api.openai.com/v1/chat/completions",
add_headers(Authorization = paste("Bearer", api_key)),
content_type_json(),
body = list(model = "gpt-4",
messages = list(list(role = "user", content = prompt)))
)
recommendations <- fromJSON(content(response,
"text"))$choices$message$content[1]
processed_data <- data %>% mutate(across(where(is.character), as.factor)) %>%
drop_na()
train_control <- trainControl(method = "cv", number = 10, savePredictions =
"final")
return(list(data = processed_data, recommendations = recommendations,
train_control = train_control, profile = dataset_profile))
}

# Function 2
ExecutePipeline <- function(pipeline_config, target_var) {
set.seed(123)
train_index <- createDataPartition(pipeline_config$data[[target_var]], p = 0.8,
list = FALSE)
train_data <- pipeline_config$data[train_index, ]
test_data <- pipeline_config$data[-train_index, ]
model_specs <- list(rf = "rf", gbm = "gbm", glmnet = "glmnet")
trained_models <- lapply(model_specs, function(method) {
train(x = train_data %>% select(-all_of(target_var)), y =
train_data[[target_var]],
method = method, trControl = pipeline_config$train_control, tuneLength =
3)
})
return(list(models = trained_models, train_data = train_data, test_data =
test_data))
}

# Function 3
SmartHyperparameterTuning <- function(data, target_var, model_type, budget = 50) {
param_suggestions <- CallLLM(prompt)
# budget controls both how many parameter combinations caret evaluates
# and the number of CV folds, making the argument concretely affect
# computational cost and search thoroughness.
tune_length <- max(3L, min(10L, as.integer(budget / 5)))
n_folds <- max(5L, min(10L, as.integer(budget / 3)))
tune_control <- trainControl(method = "cv", number = n_folds)
set.seed(123)
tuned_model <- train(
x = data %>% select(-all_of(target_var)),
y = data[[target_var]],
method = model_type,
trControl = tune_control,
tuneLength = tune_length
)
return(list(model = tuned_model, suggestions = param_suggestions,
best_params = tuned_model$bestTune))
}

# Function 4
InterpretModel <- function(model, data, target_var, api_key) {
importance_scores <- varImp(model)$importance
importance_df <- data.frame(
feature = rownames(importance_scores), importance = importance_scores[, 1]
) %>% arrange(desc(importance))
response <- POST(
url = "https://api.openai.com/v1/chat/completions",
add_headers(Authorization = paste("Bearer", api_key)),
content_type_json(),
body = list(model = "gpt-4", messages = list(list(role = "user", content =
prompt)))
)
interpretation <- fromJSON(content(response, "text"))$choices$message$content[1]
return(list(importance = importance_df, interpretation = interpretation))
}

# Function 5
SmartCrossValidation <- function(data, target_var, api_key, time_column = NULL) {
data_characteristics <- list(
has_time = !is.null(time_column),
n_samples = nrow(data),
target_balance = if(is.factor(data[[target_var]]))
min(table(data[[target_var]])) / nrow(data) else NA
)
ifelse(is.na(data_characteristics$target_balance), 0,
response <- POST(
url = "https://api.openai.com/v1/chat/completions",
add_headers(Authorization = paste("Bearer", api_key)),
content_type_json(),
body = list(model = "gpt-4", messages = list(list(role = "user", content =
prompt)))
)

# Function 6
)
response <- POST(
url = "https://api.openai.com/v1/chat/completions",
add_headers(Authorization = paste("Bearer", api_key)),
content_type_json(),
body = list(model = "gpt-4", messages = list(list(role = "user", content =
prompt)))
)
interpretation <- fromJSON(content(response, "text"))$choices$message$content[1]
return(list(metrics = performance, interpretation = interpretation))
}

# Function 7
AutomatedFeatureAnalysis <- function(model, data, target_var, api_key) {
base_importance <- varImp(model)$importance
importance_df <- data.frame(
feature = rownames(base_importance), importance = base_importance[, 1]
) %>% arrange(desc(importance))
numeric_features <- data %>% select(where(is.numeric), -all_of(target_var))
feature_cors <- cor(numeric_features, use = "complete.obs")
high_cor_pairs <- sum(abs(feature_cors) > 0.7 & upper.tri(feature_cors))
response <- POST(
url = "https://api.openai.com/v1/chat/completions",
add_headers(Authorization = paste("Bearer", api_key)),
content_type_json(),
body = list(model = "gpt-4", messages = list(list(role = "user", content =
prompt)))
)
interpretation <- fromJSON(content(response, "text"))$choices$message$content[1]
return(list(importance_table = importance_df, interpretation = interpretation,
high_correlations = high_cor_pairs))
}

# Function 8
SmartMetricSelection <- function(data, target_var, task_objective, api_key) {
task_profile <- list(
target_type = class(data[[target_var]]),
n_classes = if(is.factor(data[[target_var]]))
length(levels(data[[target_var]])) else NA
)
prompt <- sprintf("Recommend metrics for: Type %s, Classes %s, Objective: %s",
task_profile$target_type, task_profile$n_classes,
task_objective)
response <- POST(
url = "https://api.openai.com/v1/chat/completions",
add_headers(Authorization = paste("Bearer", api_key)),
content_type_json(),
body = list(model = "gpt-4", messages = list(list(role = "user", content =
prompt)))
)
recommendations <- fromJSON(content(response,
"text"))$choices$message$content[1]
return(list(task_profile = task_profile, recommendations = recommendations))
}

# Function 9
ComprehensiveEvaluation <- function(model, test_data, target_var, api_key) {
predictions <- predict(model, newdata = test_data %>% select(-
all_of(target_var)))
actual <- test_data[[target_var]]
metrics_summary <- if(is.factor(actual)) {
conf_matrix <- confusionMatrix(predictions, actual)
list(accuracy = conf_matrix$overall["Accuracy"],
kappa = conf_matrix$overall["Kappa"],
sensitivity = conf_matrix$byClass["Sensitivity"])
} else {
list(rmse = sqrt(mean((predictions - actual)^2)),
mae = mean(abs(predictions - actual)),
r_squared = cor(predictions, actual)^2)
}
prompt <- sprintf("Interpret evaluation: %s. Assess production readiness.",
paste(capture.output(print(metrics_summary)), collapse =
"\n"))
response <- POST(
url = "https://api.openai.com/v1/chat/completions",
add_headers(Authorization = paste("Bearer", api_key)),
content_type_json(),
body = list(model = "gpt-4", messages = list(list(role = "user", content =
prompt)))
)
interpretation <- fromJSON(content(response, "text"))$choices$message$content[1]
return(list(metrics = metrics_summary, interpretation = interpretation))
}

# Function 10
BiasAnalysis <- function(sensitive_attr) {
data %>% mutate(prediction = predictions, actual = !!sym(target_var)) %>%
group_by(!!sym(sensitive_attr)) %>%
summarise(n = n(), accuracy = mean(prediction == actual),
positive_rate = mean(prediction == levels(prediction)[2]))
}

# Function 11
PrepareModelDeployment <- function(model, data, target_var, model_name, api_key) {
deployment_dir <- file.path(getwd(), "model_deployment", model_name)
dir.create(deployment_dir, recursive = TRUE, showWarnings = FALSE)
model_path <- file.path(deployment_dir, paste0(model_name, ".rds"))
saveRDS(model, file = model_path)
preprocessing_info <- list(
required_columns = names(data %>% select(-all_of(target_var))),
column_types = sapply(data %>% select(-all_of(target_var)), class)
)
saveRDS(preprocessing_info, file = file.path(deployment_dir,
"preprocessing_spec.rds"))
model_metadata <- list(
model_name = model_name, algorithm = model$method,
training_date = Sys.time(), best_parameters = model$bestTune
)
saveRDS(model_metadata, file = file.path(deployment_dir, "metadata.rds"))
BenchmarkPerformance <- function(model, test_data, n_iterations = 50) {
timings <- replicate(n_iterations, {
start <- Sys.time()
predict(model, newdata = test_data %>% select(-all_of(target_var)))
as.numeric(difftime(Sys.time(), start, units = "secs"))
})
list(median_time = median(timings), throughput = nrow(test_data) /
mean(timings))
}
performance_benchmark <- BenchmarkPerformance(model, data)
response <- POST(
url = "https://api.openai.com/v1/chat/completions",
add_headers(Authorization = paste("Bearer", api_key)),
content_type_json(),
body = list(model = "gpt-4", messages = list(list(role = "user", content =
prompt)))
)
recommendations <- fromJSON(content(response,
"text"))$choices$message$content[1]
return(list(deployment_path = deployment_dir, metadata = model_metadata,
performance = performance_benchmark, recommendations =
recommendations))
}

# Key Assignments
processed_data <- data %>% mutate(across(where(is.character), as.factor)) %>%
train_data <- pipeline_config$data[train_index, ]
test_data <- pipeline_config$data[-train_index, ]
model_specs <- list(rf = "rf", gbm = "gbm", glmnet = "glmnet")

# End of Chapter 8