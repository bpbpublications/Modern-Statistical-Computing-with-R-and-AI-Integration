# ============================================================================
# Chapter 4: R Code - Clean Extraction
# ============================================================================

# Required Libraries
library(broom)
library(car)
library(effsize)
library(httr2)
library(jsonlite)
library(nortest)
library(pwr)
library(tidyverse)

# Functions

# Function 1
analyze_data_characteristics <- function(data, x_var, y_var) {
profile <- list()
profile$n_observations <- nrow(data)
profile$x_type <- class(data[[x_var]])[1]
profile$x_unique <- length(unique(data[[x_var]]))
if (!is.null(y_var)) {
profile$y_type <- class(data[[y_var]])[1]
profile$analysis_type <- "bivariate"
# Check normality for numeric outcomes
if (profile$y_type %in% c("numeric", "integer")) {
y_data <- data[[y_var]][!is.na(data[[y_var]])]
profile$y_normality <- shapiro.test(y_data)$p.value > 0.05
}
} else {
profile$analysis_type <- "univariate"
}
return(profile)
}

# Function 2
generate_test_recommendations <- function(profile, purpose) {
recs <- list()
# Two-group comparison scenario
if (profile$analysis_type == "bivariate" && profile$x_unique == 2) {
if (profile$y_normality && profile$n_observations >= 30) {
recs$primary <- "Independent t-test"
recs$alternatives <- c("Mann-Whitney U", "Permutation test")
recs$rationale <- "Normal distribution and adequate sample size support
parametric test"
} else {
recs$primary <- "Mann-Whitney U test"
recs$alternatives <- c("Independent t-test", "Bootstrap test")
recs$rationale <- "Non-normality or small sample favors non-parametric
approach"
}
}
# Multi-group comparison scenario
if (profile$analysis_type == "bivariate" && profile$x_unique > 2) {
if (profile$y_normality) {
recs$primary <- "One-way ANOVA"
recs$alternatives <- c("Kruskal-Wallis", "Welch ANOVA")
recs$rationale <- "Multiple groups with normal outcome support ANOVA"
} else {
recs$primary <- "Kruskal-Wallis test"
recs$alternatives <- c("ANOVA with transformation", "Permutation ANOVA")
recs$rationale <- "Non-normal distribution requires non-parametric multi-
group test"
}
}
return(recs)
}

# Function 3
