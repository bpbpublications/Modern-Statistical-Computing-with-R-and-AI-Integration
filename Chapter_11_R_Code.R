# ==============================================================================
# Chapter 11: AI-Powered Documentation and Research Ethics
# Complete R Code - Manually Verified
# Source: 2730_11_accepted_SS_AU_Revised.pdf
# ==============================================================================

# ------------------------------------------------------------------------------
# Setup: Required Libraries
# ------------------------------------------------------------------------------
library(httr)
library(jsonlite)
library(yaml)  # For YAML manifest files

# ------------------------------------------------------------------------------
# Section 1: Automated Documentation Generation
# ------------------------------------------------------------------------------

# Generate methods documentation from analysis code
generate_methods_doc <- function(code_snippet, context, api_key) {
  prompt <- paste("Generate methods documentation for:",
                  "\nCode:", code_snippet,
                  "\nContext:", context,
                  "\nInclude: purpose, assumptions, interpretation guidance")
  
  response <- POST(
    "https://api.openai.com/v1/chat/completions",
    add_headers(Authorization = paste("Bearer", api_key),
                `Content-Type` = "application/json"),
    body = toJSON(list(
      model = "gpt-4",
      messages = list(list(role = "user", content = prompt)),
      temperature = 0.2  # Low temperature for consistency
    ), auto_unbox = TRUE)
  )
  
  content(response)$choices[[1]]$message$content
}

# Example usage (commented out - requires API key)
# docs <- generate_methods_doc(analysis_code, research_context, api_key)


# ------------------------------------------------------------------------------
# Section 2: AI-Powered Code Comment Generator
# ------------------------------------------------------------------------------

generate_code_comments <- function(code_text, audience = "technical", api_key) {
  prompt <- sprintf(
    "Add explanatory comments to this R code for a %s audience:\n%s",
    audience, code_text
  )
  
  response <- POST(
    "https://api.openai.com/v1/chat/completions",
    add_headers(Authorization = paste("Bearer", api_key)),
    body = toJSON(list(
      model = "gpt-4",
      messages = list(list(role = "user", content = prompt))
    ), auto_unbox = TRUE)
  )
  
  content(response)$choices[[1]]$message$content
}

# Example: Generate comments for statistical analysis
raw_code <- "t.test(group1, group2, var.equal = FALSE)"
# commented_code <- generate_code_comments(raw_code, "domain-expert", api_key)


# ------------------------------------------------------------------------------
# Section 3: Research Documentation System
# ------------------------------------------------------------------------------

# Initialize AI assistant for documentation tasks
create_assistant <- function(api_key, model = "gpt-4") {
  list(
    key = api_key,
    model = model,
    endpoint = "https://api.openai.com/v1/chat/completions"
  )
}

# Generate documentation from code and description
generate_documentation <- function(assistant, code, description) {
  prompt <- sprintf("Document this analysis:\n%s\nContext: %s", code, description)
  
  response <- POST(
    assistant$endpoint,
    add_headers(Authorization = paste("Bearer", assistant$key)),
    body = toJSON(list(
      model = assistant$model,
      messages = list(list(role = "user", content = prompt)),
      temperature = 0.2
    ), auto_unbox = TRUE)
  )
  
  content(response)$choices[[1]]$message$content
}


# ------------------------------------------------------------------------------
# Section 4: Ethics Tracking System
# ------------------------------------------------------------------------------

# Log AI system usage
log_ai_usage <- function(log, task, system, details) {
  log$entries[[length(log$entries) + 1]] <- list(
    time = Sys.time(),
    task = task,
    system = system,
    details = details
  )
  log
}

# Initialize ethics log
ethics_log <- list(
  project = "Research Documentation",
  entries = list()
)

# Example workflow (requires API key)
# assistant <- create_assistant(Sys.getenv("OPENAI_API_KEY"))
# analysis_code <- "lm(mpg ~ wt + hp, data = mtcars)"
# docs <- generate_documentation(assistant, analysis_code, "Regression")
# ethics_log <- log_ai_usage(ethics_log, "Documentation", "GPT-4", docs)


# ------------------------------------------------------------------------------
# Section 5: AI Configuration Tracking for Reproducibility
# ------------------------------------------------------------------------------

# Create reproducibility manifest
create_ai_manifest <- function(project_name) {
  list(
    project = project_name,
    created = Sys.time(),
    ai_systems = list()
  )
}

# Log AI configuration
log_ai_config <- function(manifest, system_name, model, version, temperature, prompt) {
  manifest$ai_systems[[length(manifest$ai_systems) + 1]] <- list(
    system = system_name,
    model = model,
    version = version,
    temperature = temperature,
    prompt_template = prompt,
    timestamp = Sys.time()
  )
  manifest
}

# Save manifest for reproducibility
save_manifest <- function(manifest, filepath) {
  write_yaml(manifest, filepath)
  message("Reproducibility manifest saved to: ", filepath)
  invisible(manifest)
}

# Example usage (commented out)
# manifest <- create_ai_manifest("Research Project")
# manifest <- log_ai_config(manifest, "Documentation", "GPT-4", "2024-03", 0.2, prompt)
# save_manifest(manifest, "ai_reproducibility.yml")


# ------------------------------------------------------------------------------
# Section 6: AI-Assisted Literature Review System
# ------------------------------------------------------------------------------

# Search and summarize academic literature
lit_review_search <- function(query, database = "pubmed") {
  # Simulated literature database interaction
  # In practice, integrate with PubMed, Scopus, or other APIs
  
  # Return structure for search results
  list(
    query = query,
    database = database,
    results = list(),
    timestamp = Sys.time()
  )
}

# AI-powered abstract summarization
summarize_abstract <- function(abstract_text, focus, api_key) {
  prompt <- sprintf(
    "Summarize this abstract focusing on %s:\n%s\n\nExtract: methods, key findings, limitations",
    focus, abstract_text
  )
  
  response <- POST(
    "https://api.openai.com/v1/chat/completions",
    add_headers(Authorization = paste("Bearer", api_key)),
    body = toJSON(list(
      model = "gpt-4",
      messages = list(list(role = "user", content = prompt))
    ), auto_unbox = TRUE)
  )
  
  # API call to generate summary (requires valid API key)
  # Returns structured summary
  content(response)$choices[[1]]$message$content
}

# Track literature review progress
review_log <- list(
  search_date = Sys.Date(),
  papers_reviewed = 0,
  inclusion_criteria = list(),
  excluded = list()
)


# ==============================================================================
# End of Chapter 11 R Code
# ==============================================================================
