# ============================================================================
# Chapter 2: R Code - Clean Extraction
# ============================================================================

# Required Libraries
library(corrplot)
library(ggplot2)
library(httr2)
library(jsonlite)
library(keyring)
library(tidyverse)

# Functions

# Function 1
safe_ratio <- function(numerator, denominator) {
if (is.na(denominator) || denominator == 0) {
return(NA_real_)
}
numerator / denominator
}

# Function 2
safe_percent <- function(numerator, denominator, digits = 2) {
round(100 * safe_ratio(numerator, denominator), digits)
}

# Function 3
get_openai_key <- function(service = "openai_api", username = "my_ai_assistant") {
env_key <- Sys.getenv("OPENAI_API_KEY", unset = "")
if (nchar(env_key) > 20) {
return(env_key)
}
if (!requireNamespace("keyring", quietly = TRUE)) {
return("")
}
tryCatch({
keyring::key_get(service, username = username)
}, error = function(e) {
""
})
}

# Function 4
create_ai_data_profiler <- function(api_key = get_openai_key()) {
ai_profiler <- list(api_key = api_key)
ai_profiler
}

# Function 5
add_structure_analysis <- function(ai_profiler) {
ai_profiler$analyze_data_structure <- function(data, dataset_name = "Dataset") {
structure_metrics <- list(
dataset_name = dataset_name,
dimensions = c(rows = nrow(data), columns = ncol(data)),
variable_types = table(vapply(data, function(x) class(x)[1], character(1))),
missing_patterns = vapply(data, function(x) sum(is.na(x)), numeric(1)),
memory_usage_bytes = as.numeric(object.size(data)),
duplicate_rows = sum(duplicated(data))
)
list(structure = structure_metrics)
}
ai_profiler
}

# Function 6
add_quality_indicators <- function(ai_profiler) {
ai_profiler$calculate_quality <- function(data) {
total_cells <- nrow(data) * ncol(data)
numeric_mask <- vapply(data, is.numeric, logical(1))
numeric_data <- data[numeric_mask]
numeric_outliers <- 0
if (ncol(numeric_data) > 0) {
numeric_outliers <- sum(vapply(numeric_data, function(x) {
q1 <- stats::quantile(x, 0.25, na.rm = TRUE)
q3 <- stats::quantile(x, 0.75, na.rm = TRUE)
iqr <- q3 - q1
sum(x < (q1 - 1.5 * iqr) | x > (q3 + 1.5 * iqr), na.rm = TRUE)
}, numeric(1)))
}
list(
completeness_ratio = 1 - safe_ratio(sum(is.na(data)), total_cells),
numeric_outliers = numeric_outliers
)
}
ai_profiler
}

# Function 7
add_ai_assessment <- function(ai_profiler) {
ai_profiler$assess_with_ai <- function(data, dataset_name = "Dataset",
domain_context = "") {
sa <- ai_profiler$analyze_data_structure(data, dataset_name)
qm <- ai_profiler$calculate_quality(data)
ctx <- paste0("Dataset: ", dataset_name, "\nDomain: ",
ifelse(domain_context == "", "General", domain_context),
"\nDimensions: ", sa$structure$dimensions["rows"], " x ",
sa$structure$dimensions["columns"],
"\nCompleteness: ", round(100 * qm$completeness_ratio, 2), "%",
"\nEstimated numeric outliers: ", qm$numeric_outliers)
ai_text <- chat_completion_or_stub(
user_prompt = paste("Review this data quality context and provide:",
"1) quality diagnosis, 2) top cleaning priorities, 3) key caveats.\n\n",
ctx),
system_prompt = "You are an expert data quality analyst.",
api_key = ai_profiler$api_key)
list(structural_analysis = sa, quality_metrics = qm, context = ctx,
ai_assessment = ai_text)
}
ai_profiler
}

# Function 8
assess_data_quality <- function(data, domain_context, ai_profiler_obj) {
ai_profiler_obj$assess_with_ai(
data = data,
dataset_name = deparse(substitute(data)),
domain_context = domain_context
)
}

# Function 9
assess_data_quality <- function(data, domain_context, ai_profiler_obj) {
ai_profiler_obj$assess_with_ai(
data = data,
dataset_name = deparse(substitute(data)),
domain_context = domain_context
)
}

# Function 10
create_relationship_analyzer <- function(api_key = get_openai_key()) {
list(api_key = api_key)
}

# Function 11
add_correlation_analysis <- function(analyzer) {
analyzer$analyze_correlations <- function(data, threshold = 0.3) {
num_data <- data[vapply(data, is.numeric, logical(1))]
if (ncol(num_data) < 2)
return(list(correlation_matrix = NULL, significant_correlations =
data.frame(),
message = "Insufficient numeric variables"))
corr <- stats::cor(num_data, use = "pairwise.complete.obs")
idx <- which(abs(corr) > threshold & abs(corr) < 1, arr.ind = TRUE)
details <- data.frame(Variable_1 = rownames(corr)[idx[,1]],
Variable_2 = colnames(corr)[idx[,2]],
Correlation = corr[idx], stringsAsFactors = FALSE)
if (nrow(details) > 0) {
key <- paste(pmin(details$Variable_1, details$Variable_2),
pmax(details$Variable_1, details$Variable_2), sep = "__")
details <- details[!duplicated(key), , drop = FALSE]
details$Strength <- cut(abs(details$Correlation), breaks = c(0,.3,.5,.7,1),
labels = c("Weak","Moderate","Strong","Very
Strong"))
details <- details[order(abs(details$Correlation), decreasing = TRUE), ,
drop = FALSE]
rownames(details) <- NULL
}
list(correlation_matrix = corr, significant_correlations = details)
}
analyzer
}

# Function 12
add_ai_interpretation <- function(analyzer) {
analyzer$interpret_relationships <- function(correlation_results, domain_context
= "") {
if (is.null(correlation_results$correlation_matrix))
return(list(correlation_analysis = correlation_results,
ai_interpretation = "Insufficient numeric features for
interpretation."))
top_n <- head(correlation_results$significant_correlations, 6)
top_text <- if (nrow(top_n) == 0) "No correlations above threshold." else
paste(apply(top_n, 1, function(r)
paste0(r[["Variable_1"]], " <-> ", r[["Variable_2"]],
" (r=", round(as.numeric(r[["Correlation"]]), 3), ")")),
collapse = "; ")
ai_text <- chat_completion_or_stub(
user_prompt = paste("Interpret correlation findings for",
ifelse(domain_context == "", "general", domain_context), "data.",
"Discuss mechanisms, confounding risk, and next analyses.\n\n", top_text),
system_prompt = "You are an expert in statistical relationship
interpretation.",
api_key = analyzer$api_key)
list(correlation_analysis = correlation_results, ai_interpretation = ai_text)
}
analyzer
}

# Function 13
create_intelligent_cleaner <- function(api_key = get_openai_key()) {
list(api_key = api_key)
}

# Function 14
add_missing_analysis <- function(cleaner) {
cleaner$analyze_missing_data <- function(data) {
missing_count <- vapply(data, function(x) sum(is.na(x)), numeric(1))
missing_pct <- round(100 * missing_count / nrow(data), 2)
severity <- ifelse(
missing_pct == 0, "Complete",
ifelse(missing_pct <= 5, "Minimal", ifelse(missing_pct <= 15, "Moderate",
"Substantial"))
)
summary_df <- data.frame(
variable = names(missing_count),
missing_count = as.numeric(missing_count),
missing_percentage = as.numeric(missing_pct),
severity = severity,
stringsAsFactors = FALSE
)
summary_df <- summary_df[order(summary_df$missing_percentage, decreasing =
TRUE), , drop = FALSE]
rownames(summary_df) <- NULL
list(
variable_summary = summary_df,
total_complete_cases = sum(stats::complete.cases(data)),
completeness_ratio = safe_percent(sum(stats::complete.cases(data)),
nrow(data), digits = 2)
)
}
cleaner
}

# Function 15
add_cleaning_strategy <- function(cleaner) {
cleaner$recommend_cleaning_strategy <- function(data, domain_context = "") {
miss <- cleaner$analyze_missing_data(data)
num_data <- data[vapply(data, is.numeric, logical(1))]
outlier_summary <- if (ncol(num_data) > 0) {
counts <- vapply(num_data, function(x) {
q <- stats::quantile(x, c(.25, .75), na.rm = TRUE); iqr <- diff(q)
sum(x < q[1] - 1.5*iqr | x > q[2] + 1.5*iqr, na.rm = TRUE)
}, numeric(1))
data.frame(variable = names(counts), outlier_count = as.numeric(counts),
stringsAsFactors = FALSE)
} else data.frame(variable = character(0), outlier_count = numeric(0),
stringsAsFactors = FALSE)
prompt <- paste("Missingness:\n",
utils::capture.output(print(miss$variable_summary)),
"\nOutliers:\n", utils::capture.output(print(outlier_summary)),
collapse = "\n")
ai_text <- chat_completion_or_stub(
user_prompt = paste("Cleaning recommendations for",
ifelse(domain_context == "", "general", domain_context),
"data. Include missing value strategy, outlier handling, validation
checks.\n\n", prompt),
system_prompt = "You are a meticulous data cleaning specialist.",
api_key = cleaner$api_key)
list(missing_analysis = miss, outlier_summary = outlier_summary,
ai_recommendations = ai_text)
}
cleaner
}

# Function 16
analyze_missing_patterns_ai <- function(data, domain_context = "") {
missing_df <- as.data.frame(is.na(data), stringsAsFactors = FALSE)
pattern_key <- apply(missing_df, 1, function(row) paste(as.integer(row),
collapse = "|"))
pattern_table <- sort(table(pattern_key), decreasing = TRUE)
pattern_df <- data.frame(
pattern = names(pattern_table),
frequency = as.integer(pattern_table),
stringsAsFactors = FALSE
)
list(
missing_patterns = pattern_df,
pattern_statistics = list(
total_patterns = nrow(pattern_df),
domain_context = domain_context
)
)
}

# Function 17
detect_and_recommend_outliers <- function(data, domain_context = "") {
numeric_cols <- names(data)[vapply(data, is.numeric, logical(1))]
outlier_results <- list()
for (col in numeric_cols) {
x <- data[[col]]
q <- stats::quantile(x, c(0.25, 0.75), na.rm = TRUE); iqr <- diff(q)
iqr_idx <- which(x < q[1] - 1.5*iqr | x > q[2] + 1.5*iqr)
s <- stats::sd(x, na.rm = TRUE)
z_idx <- if (is.na(s) || s == 0) integer(0) else
which(abs((x - mean(x, na.rm = TRUE)) / s) > 3)
all_idx <- sort(unique(c(iqr_idx, z_idx)))
consensus <- all_idx[vapply(all_idx, function(i)
(i %in% iqr_idx) + (i %in% z_idx) >= 2, logical(1))]
outlier_results[[col]] <- list(
consensus_indices = consensus,
outlier_values = if (length(consensus) > 0) x[consensus] else numeric(0),
detection_methods = list(iqr = iqr_idx, zscore = z_idx))
}
outlier_results
}

# Function 18
add_exploration_step <- function(action, result_summary) {
commentary <- chat_completion_or_stub(
user_prompt = paste("Action:", action, "\nResult summary:",
result_summary,
"\nGive concise exploratory commentary and one next-
step suggestion."),
system_prompt = "You are an interactive exploratory data analysis guide.",
api_key = api_key)
step <- list(timestamp = Sys.time(), action = action,
result_summary = result_summary, ai_commentary = commentary)
history[[length(history) + 1]] <<- step
step
}

# Function 19
create_viz_consultant <- function(api_key = get_openai_key()) {
list(api_key = api_key)
}

# Function 20
add_viz_analysis <- function(consultant) {
consultant$analyze_viz_potential <- function(data, target_audience =
"technical") {
type <- vapply(data, function(x) class(x)[1], character(1))
uvals <- vapply(data, function(x) length(unique(stats::na.omit(x))),
numeric(1))
mpct <- vapply(data, function(x) safe_percent(sum(is.na(x)), length(x), 1),
numeric(1))
data.frame(
variable = names(data), type = type, unique_values = uvals, missing_pct =
mpct,
viz_type = ifelse(type %in% c("numeric","integer"),
ifelse(uvals > 20, "continuous", "discrete_numeric"),
ifelse(uvals <= 10, "categorical_low", "categorical_high")),
viz_priority = ifelse(mpct < 5, "high", ifelse(mpct < 15, "medium",
"low")),
target_audience = target_audience, stringsAsFactors = FALSE)
}
consultant$recommend_visualizations <- function(data, analytical_objectives =
"",
target_audience = "technical")
{
analysis <- consultant$analyze_viz_potential(data, target_audience)
prompt <- paste("Variables:\n", utils::capture.output(print(analysis)),
"\nGenerate 5 visualization recommendations with rationale and ggplot2
templates.",
"Audience:", target_audience, "Objective:", analytical_objectives, collapse
= "\n")
ai_text <- chat_completion_or_stub(user_prompt = prompt,
system_prompt = "You are an expert data visualization consultant.",
api_key = consultant$api_key, max_tokens = 1000)
list(variable_analysis = analysis, ai_strategy = ai_text)
}
consultant
}

# Function 21
create_tidyverse_enhancer <- function(api_key = get_openai_key()) {
list(api_key = api_key)
}

# Function 22
add_feature_engineering <- function(enhancer) {
enhancer$suggest_feature_engineering <- function(data, analytical_objective =
"",
domain_context = "") {
num_vars <- names(data)[vapply(data, is.numeric, logical(1))]
cat_vars <- names(data)[vapply(data, function(x)
is.factor(x)||is.character(x), logical(1))]
prompt <- paste("Numeric vars:", paste(num_vars, collapse=", "), "\n",
"Categorical vars:", paste(cat_vars, collapse=", "), "\n",
"Objective:", analytical_objective, "\nDomain:",
domain_context, "\n",
"Suggest practical feature engineering steps and caution
notes.")
ai_text <- chat_completion_or_stub(user_prompt = prompt,
system_prompt = "You are a feature engineering specialist.", api_key =
enhancer$api_key)
list(
feature_opportunities = list(
numeric_interactions = if (length(num_vars)>=2)
utils::combn(num_vars,2,simplify=FALSE) else list(),
categorical_encoding = cat_vars,
ratio_features = num_vars[vapply(num_vars,function(v)
all(data[[v]]>0,na.rm=TRUE),logical(1))]
),
ai_suggestions = ai_text)
}
enhancer
}

# Function 23
add_pipeline_optimization <- function(enhancer) {
enhancer$optimize_data_pipeline <- function(data, target_analysis =
"exploratory") {
factor_candidates <- names(data)[vapply(data, function(x) is.character(x) &&
safe_ratio(length(unique(x)), length(x)) < 0.1, logical(1))]
grouping_candidates <- names(data)[vapply(data, function(x) (is.factor(x) ||
is.character(x)) && length(unique(x)) <= 20, logical(1))]
list(
target_analysis = target_analysis,
memory_optimization = list(factor_conversion_candidates =
factor_candidates),
grouping_opportunities = list(categorical_grouping_vars =
grouping_candidates)
)
}
enhancer
}

# Function 24
create_documentation_generator <- function(api_key = get_openai_key()) {
list(api_key = api_key)
}

# Function 25
add_data_dictionary <- function(generator) {
generator$generate_data_dictionary <- function(data, dataset_name = "Dataset",
domain_context = "") {
ctx <- ifelse(domain_context == "", "general", domain_context)
data.frame(
Variable_Name = names(data),
Data_Type = vapply(data, function(x) class(x)[1], character(1)),
Missing_Count = vapply(data, function(x) sum(is.na(x)), numeric(1)),
Missing_Percentage = vapply(data, function(x) safe_percent(sum(is.na(x)),
length(x), 2), numeric(1)),
Unique_Values = vapply(data, function(x)
length(unique(stats::na.omit(x))), numeric(1)),
Min_Value = vapply(data, function(x) if(is.numeric(x)) round(min(x,
na.rm=TRUE),3) else NA_real_, numeric(1)),
Max_Value = vapply(data, function(x) if(is.numeric(x)) round(max(x,
na.rm=TRUE),3) else NA_real_, numeric(1)),
Mean_Value = vapply(data, function(x) if(is.numeric(x)) round(mean(x,
na.rm=TRUE),3) else NA_real_, numeric(1)),
Description = vapply(data, function(x)
if (is.numeric(x)) paste("Numeric variable from", dataset_name)
else paste("Categorical/text variable in", ctx, "domain"), character(1)),
stringsAsFactors = FALSE)
}
generator
}

# Function 26
add_comprehensive_docs <- function(generator) {
generator$generate_comprehensive_documentation <- function(data, dataset_name =
"Dataset", domain_context = "") {
dictionary <- generator$generate_data_dictionary(data, dataset_name,
domain_context)
list(
data_dictionary = dictionary,
overview_stats = list(
total_observations = nrow(data),
total_variables = ncol(data),
completeness_ratio = safe_percent(sum(stats::complete.cases(data)),
nrow(data), 2),
memory_size_bytes = as.numeric(object.size(data)),
variable_types = table(vapply(data, function(x) class(x)[1],
character(1)))
),
documentation_date = Sys.Date()
)
}
generator
}

# Function 27
create_eda_report_generator <- function() {
list(
generate_report = function(data, domain_context = "general",
analytical_objectives = "exploratory analysis") {
types <- table(vapply(data, function(x) class(x)[1], character(1)))
list(
executive_summary = paste(
"Executive Summary:\n",
"Automated EDA generated for", domain_context, "domain.",
"Objective:", analytical_objectives
),
data_overview = paste(
"Data Overview:\n",
"Rows:", nrow(data), "Columns:", ncol(data),
"Types:", paste(names(types), collapse = ", ")
),
quality_summary = paste(
"Quality Summary:\n",
"Complete cases:", safe_percent(sum(stats::complete.cases(data)),
nrow(data), 1), "%.",
"Variables with missing values:", sum(vapply(data, function(x)
any(is.na(x)), logical(1)))
),
conclusions = paste(
"Conclusions:\n",
"Dataset is ready for", analytical_objectives,
"after addressing the highlighted quality issues."
)
)
}
)
}

# Key Assignments
packages <- c("tidyverse", "httr2", "jsonlite", "keyring", "ggplot2", "corrplot")
env_key <- Sys.getenv("OPENAI_API_KEY", unset = "")
