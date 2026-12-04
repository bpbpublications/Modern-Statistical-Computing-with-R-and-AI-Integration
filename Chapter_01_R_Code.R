# ============================================================================
# Chapter 1: R Code - Clean Extraction
# ============================================================================

# Required Libraries
library(dplyr)
library(ggplot2)
library(httr2)
library(jsonlite)
library(keyring)

# Functions

# Function 1
get_my_openai_key <- function() {
tryCatch({
keyring::key_get("openai_api", username = "my_ai_assistant")
}, error = function(e) {
stop(" API key not found! Please run keyring::key_set() first.")
})
}

# Function 2
safe_practices_checklist <- function() {
cat(" SAFETY CHECKLIST FOR AI-ENHANCED STATISTICS\n")
cat("=============================================\n\n")
checklist <- list(
"Store API keys securely with keyring package",
"Never put API keys in your R scripts",
"Don't share sensitive data with AI services",
"Always verify AI suggestions with your own knowledge",
"Keep backups of your work",
"Document when you use AI assistance",
"Check AI responses for accuracy before using them"
)
for(item in checklist) {
cat(item, "\n")
}
cat("\n NEVER DO THIS:\n")
never_do <- list(
"api_key <- 'sk-1234567890abcdef' # Don't hardcode keys!",
"Share confidential data with AI",
"Trust AI results without verification",
"Forget to cite AI assistance in reports"
)
for(item in never_do) {
cat(item, "\n")
}
}

# Function 3
track_ai_usage <- function() {
cat("MANAGING AI COSTS\n")
cat("===================\n\n")
tips <- list(
"Start with small datasets for learning",
"Use AI for specific questions, not general chat",
"Be specific in your questions to get better answers",
"Learn from AI responses to ask better questions",
"Most learning projects cost less than $5",
"Set up billing alerts in your OpenAI account"
)
for(tip in tips) {
cat(tip, "\n")
}
}

# Function 4
create_ai_stats_helper <- function() {
# Get your API key
api_key <- get_my_openai_key()
# Create your AI assistant
ai_helper <- list(
# Function to ask AI about your data
ask_about_data = function(question, data_info = "") {
# Prepare the message for AI
message_to_ai <- paste0(
"I'm learning statistics with R. Here's my question: ", question,
if (data_info != "") paste0("\n\nMy data info: ", data_info) else "",
)
# Prepare the request to OpenAI
response <- httr2::request("https://api.openai.com/v1/chat/completions") |>
httr2::req_headers(
"Authorization" = paste("Bearer", api_key),
"Content-Type" = "application/json"
) |>
httr2::req_body_json(list(
model = "gpt-4o-mini",
messages = list(
list(
role = "system",
),
list(
role = "user",
content = message_to_ai
)
),
temperature = 0.3,
max_tokens = 1000
)) |>
httr2::req_perform()
# Get the AI's response
ai_response <- httr2::resp_body_json(response)
ai_answer <- ai_response$choices[[1]]$message$content
# Show the answer nicely
cat("AI Assistant Says:\n")
cat("=====================================\n")
cat(ai_answer)
cat("\n=====================================\n")
return(ai_answer)
},
# Function to get help with R code
debug_my_code = function(code_problem) {
question <- paste0(
"I'm having trouble with this R code: ", code_problem,
"\n\nCan you help me fix it and explain what went wrong?"
)
return(ai_helper$ask_about_data(question))
}
)
return(ai_helper)
}

# Function 5
log_ai_interaction <- function(prompt, response) {
write.csv(
data.frame(timestamp = Sys.time(), prompt = prompt, response = response),
"ai_log.csv", append = TRUE
)
}

# Function 6
troubleshoot_helper <- function(problem_type) {
solutions <- list(
"api_error" = c(
"Check your internet connection",
"Verify your API key is correct",
"Make sure you have credits in your OpenAI account",
"Try the request again (sometimes servers are busy)"
),
"r_error" = c(
"Check for typos in your code",
"Make sure all packages are loaded",
"Verify your data exists (use ls() to see variables)",
"Read error messages carefully - they often tell you what's wrong"
),
"plot_error" = c(
"Check that your data has the columns you're trying to plot",
"Make sure ggplot2 is loaded",
"Verify column names are spelled correctly",
"Check that your data types match what you're trying to plot"
)
)
if(problem_type %in% names(solutions)) {
cat("! SOLUTIONS FOR", toupper(problem_type), "\n")
cat("================================\n")
for(solution in solutions[[problem_type]]) {
cat(" ", solution, "\n")
}
} else {
cat("Available problem types: api_error, r_error, plot_error\n")
}
}

# Function 7
emergency_stats_help <- function() {
basic_help <- list(
"Basic Statistics" = list(
"mean(data)" = "Calculate average",
"median(data)" = "Calculate middle value",
"sd(data)" = "Calculate standard deviation",
"summary(data)" = "Get basic statistics overview"
),
" Basic Plots" = list(
"plot(x, y)" = "Simple scatter plot",
"hist(data)" = "Histogram",
"boxplot(data)" = "Box plot",
"barplot(data)" = "Bar chart"
),
" Data Exploration" = list(
"head(data)" = "See first 6 rows",
"str(data)" = "See data structure",
"names(data)" = "See column names",
"nrow(data)" = "Count rows"
)
)
cat(" EMERGENCY R REFERENCE\n")
cat("======================\n\n")
for(category in names(basic_help)) {
cat(category, "\n")
for(command in names(basic_help[[category]])) {
cat(" ", command, " - ", basic_help[[category]][[command]], "\n")
}
cat("\n")
}
}

# Function 8
create_analysis_report <- function(data_name, model_results, ai_insights) {
data_obj <- get(data_name, envir = parent.frame())
model_summary <- summary(model_results)
pvals <- model_summary$coefficients[, 4]
sig_predictors <- names(pvals)[pvals < 0.05]
sig_predictors <- setdiff(sig_predictors, "(Intercept)")
report <- list(
title = paste("Statistical Analysis Report:", data_name),
date = Sys.Date(),
analyst = "AI-Enhanced Statistics Student",
data_overview = list(
dataset_name = data_name,
sample_size = nrow(data_obj),
variables = ncol(data_obj),
analysis_type = "Multiple regression with AI interpretation"
),
key_findings = list(
r_squared = round(model_summary$r.squared, 3),
significant_predictors = sig_predictors,
model_quality = ifelse(
model_summary$r.squared > 0.7, "Strong",
ifelse(model_summary$r.squared > 0.5, "Moderate",
"Weak")
)
),
ai_interpretation = ai_insights,
next_steps = c(
"Validate findings with additional data",
"Consider interaction effects between variables",
"Explore non-linear relationships",
"Apply findings to real-world decisions"
)
)
class(report) <- "analysis_report"
}

# Function 9
print.analysis_report <- function(x, ...) {
cat(x$title, "\n")
cat("Date:", format(x$date), "\n")
cat("Analyst:", x$analyst, "\n\n")
cat("DATA OVERVIEW\n")
cat("================\n")
cat("Dataset:", x$data_overview$dataset_name, "\n")
cat("Sample size:", x$data_overview$sample_size, "observations\n")
cat("Variables:", x$data_overview$variables, "\n")
cat("Analysis type:", x$data_overview$analysis_type, "\n\n")
cat("KEY FINDINGS\n")
cat("===============\n")
cat("Model quality:", x$key_findings$model_quality, "\n")
sig <- x$key_findings$significant_predictors
sig_text <- if (length(sig) == 0) "None at p < 0.05" else paste(sig,
collapse = ", ")
cat("Significant predictors:", sig_text, "\n\n")
cat("AI INSIGHTS\n")
cat("==============\n")
cat(x$ai_interpretation, "\n\n")
cat("RECOMMENDED NEXT STEPS\n")
cat("=========================\n")
for (i in seq_along(x$next_steps)) {
cat(i, ".", x$next_steps[i], "\n")
}
invisible(x)
}

# Function 10
save_complete_analysis <- function(report_object, filename) {
# Create a folder for your work
if(!dir.exists("my_ai_analyses")) {
dir.create("my_ai_analyses")
}
# Save the R object
save(report_object, file = paste0("my_ai_analyses/", filename, ".RData"))
# Save a text summary
sink(paste0("my_ai_analyses/", filename, "_summary.txt"))
print(report_object)
sink()
# Save your plots
ggsave(paste0("my_ai_analyses/", filename, "_plots.png"),
plot = plot1, width = 10, height = 6)
cat("Analysis saved successfully!\n")
cat(" Location: my_ai_analyses/", filename, "\n")
cat(" Files created:\n")
cat(" -", filename, ".RData (R object)\n")
cat(" -", filename, "_summary.txt (text report)\n")
cat(" -", filename, "_plots.png (visualizations)\n")
}

# Function 11
create_api_manager <- function() {
# Private environment for keys
key_store <- new.env(parent = emptyenv())
list(
set_key = function(service_name, key) {
keyring::key_set(service_name, password = key)
assign(service_name, key, envir = key_store)
return(TRUE)
},
get_key = function(service_name) {
if (exists(service_name, envir = key_store)) {
return(get(service_name, envir = key_store))
}
keyring::key_get(service_name)
}
)
}

# Function 12
create_test_prompt <- function(dataset_description, research_question) {
paste(
"As a statistical expert, recommend the most appropriate test for:",
"RESEARCH QUESTION:", research_question,
"DATASET:", dataset_description,
"Please provide: 1) Recommended test(s), 2) Justification, 3) Key assumptions, 4) R code",
sep = "\n\n"
)
}

# Function 13
create_rate_limiter <- function(requests_per_minute = 60) {
timestamps <- c()
function() {
current_time <- Sys.time()
# Remove timestamps older than 1 minute
timestamps <<- timestamps[timestamps > current_time - 60]
# Check if limit reached
if (length(timestamps) >= requests_per_minute) {
oldest <- min(timestamps)
wait_time <- 60 - as.numeric(difftime(current_time, oldest, units = "secs"))
message("Rate limit reached. Waiting ", round(wait_time, 1), " seconds...")
Sys.sleep(wait_time + 0.1)
}
# Log this request
timestamps <<- c(timestamps, current_time)
return(TRUE)
}
}

# Function 14
smart_summary <- function(data, ai_assist = FALSE) {
result <- list(
summary = summary(data),
structure = str(data, give.attr = FALSE),
correlations = cor(data[sapply(data, is.numeric)], use = "complete.obs")
)
if (ai_assist && exists("query_ai")) {
summary_text <- capture.output(print(result$summary))
prompt <- paste("Interpret this dataset summary:",
paste(summary_text, collapse = "\n"))
result$ai_interpretation <- query_ai(prompt)
}
return(result)
}

# Key Assignments
my_age <- 25
my_name <- "Data Analyst"
car_data <- mtcars
average_mpg <- mean(car_data$mpg)
simple_plot <- ggplot(car_data, aes(x = Brand, y = mpg)) +
api_key <- get_my_openai_key()

# End of Chapter 1