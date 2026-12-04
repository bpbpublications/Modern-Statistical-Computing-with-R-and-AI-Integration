# ============================================================================
# Chapter 7: R Code - Clean Extraction
# ============================================================================

# Required Libraries
library(MCMCpack)
library(bayesplot)
library(broom.mixed)
library(coda)
library(ggplot2)
library(lme4)
library(loo)
library(performance)
library(posterior)
library(rstan)
library(rstanarm)
library(tidybayes)
library(tidyverse)

# Functions

# Function 1
diagnose_convergence <- function(fit) {
rhat <- rhat(fit)
neff <- neff_ratio(fit)
issues <- list()
# Check Rhat values
high_rhat <- names(rhat[rhat > 1.01])
if (length(high_rhat) > 0) {
issues$rhat <- paste("Parameters with Rhat > 1.01:",
paste(high_rhat, collapse = ", "))
}
# Check effective sample size
low_neff <- names(neff[neff < 0.1])
if (length(low_neff) > 0) {
issues$neff <- paste("Parameters with n_eff ratio < 0.1:",
paste(low_neff, collapse = ", "))
}
if (length(issues) == 0) {
return("All convergence diagnostics indicate healthy sampling.")
} else {
return(unlist(issues))
}
}

# Function 2
interpret_model_comparison <- function(comparison_results, weights) {
best_model <- rownames(comparison_results)[1]
elpd_diff <- comparison_results[2, "elpd_diff"]
se_diff <- comparison_results[2, "se_diff"]
cat("\n=== Model Comparison Interpretation ===\n\n")
cat(sprintf("Best performing model: %s\n", best_model))
if (abs(elpd_diff) < 2 * se_diff) {
cat("Decision: Models perform similarly\n")
cat("Recommendation: Consider using the simpler model or model averaging\n")
} else if (abs(elpd_diff) > 4 * se_diff) {
cat("Decision: Clear preference for best model\n")
cat("Recommendation: Use the best performing model for inference\n")
} else {
cat("Decision: Moderate preference for best model\n")
cat("Recommendation: Best model preferred, but validate with domain
knowledge\n")
}
cat("\nModel Weights indicate relative predictive performance:\n")
print(round(weights, 3))
}

# Function 3
check_model_adequacy <- function(y_obs, y_rep) {
mean_obs <- mean(y_obs)
mean_rep <- apply(y_rep, 1, mean)
var_obs <- var(y_obs)
var_rep <- apply(y_rep, 1, var)
ppp_mean <- mean(mean_rep >= mean_obs)
ppp_var <- mean(var_rep >= var_obs)
cat("\n=== Posterior Predictive Check Summary ===\n\n")
cat(sprintf("Mean - Observed: %.2f, Predicted: %.2f, PPP: %.3f\n",
mean_obs, median(mean_rep), ppp_mean))
cat(sprintf("Variance - Observed: %.2f, Predicted: %.2f, PPP: %.3f\n",
var_obs, median(var_rep), ppp_var))
if (ppp_var < 0.05 || ppp_var > 0.95) {
cat("WARNING: Variance mismatch suggests overdispersion\n")
}
}

# Function 4
bayesian_workflow <- function(data, formula, family_type = "gaussian") {
workflow_report <- list()
cat("=== Starting Bayesian Workflow ===\n\n")
# Stage 1: Model Specification
cat("Stage 1: Model Specification\n")
workflow_report$formula <- formula
workflow_report$family <- family_type
workflow_report$n_obs <- nrow(data)
# Stage 2: Prior Specification Recommendation
cat("Stage 2: Configuring priors\n")
if (family_type == "gaussian") {
prior_config <- list(
prior_intercept = normal(0, 10),
prior = normal(0, 5),
prior_aux = exponential(1)
)
} else if (family_type == "binomial") {
prior_config <- list(
prior_intercept = normal(0, 2.5),
prior = normal(0, 2.5)
)
}
# Stage 3: Model Fitting
cat("Stage 3: Fitting model with MCMC\n")
start_time <- Sys.time()
if (family_type == "gaussian") {
fit <- stan_glm(formula, data = data,
prior_intercept = prior_config$prior_intercept,
prior = prior_config$prior,
prior_aux = prior_config$prior_aux,
chains = 4, iter = 2000, warmup = 1000,
seed = 12345)
} else if (family_type == "binomial") {
fit <- stan_glm(formula, data = data,
family = binomial(),
prior_intercept = prior_config$prior_intercept,
prior = prior_config$prior,
chains = 4, iter = 2000, warmup = 1000,
seed = 12345)
}
end_time <- Sys.time()
workflow_report$computation_time <- difftime(end_time, start_time, units =
"secs")
# Stage 4: Convergence Diagnostics
cat("Stage 4: Checking convergence diagnostics\n")
rhat_vals <- rhat(fit)
neff_vals <- neff_ratio(fit)
workflow_report$convergence_issues <- list()
if (any(rhat_vals > 1.01, na.rm = TRUE)) {
workflow_report$convergence_issues$rhat <- "Some Rhat values exceed 1.01"
}
if (any(neff_vals < 0.1, na.rm = TRUE)) {
workflow_report$convergence_issues$neff <- "Low effective sample sizes
detected"
}
if (length(workflow_report$convergence_issues) == 0) {
cat(" All convergence diagnostics passed\n")
} else {
cat(" WARNING: Convergence issues detected\n")
}
# Stage 5: Model Adequacy Assessment
cat("Stage 5: Posterior predictive checking\n")
y_rep <- posterior_predict(fit)
y_obs <- model.response(model.frame(formula, data))
ppp_mean <- mean(apply(y_rep, 1, mean) >= mean(y_obs))
ppp_sd <- mean(apply(y_rep, 1, sd) >= sd(y_obs))
workflow_report$ppc_results <- list(ppp_mean = ppp_mean, ppp_sd = ppp_sd)
if (ppp_mean > 0.05 && ppp_mean < 0.95 && ppp_sd > 0.05 && ppp_sd < 0.95) {
cat(" Model appears adequate for key data features\n")
} else {
cat(" WARNING: Potential model misspecification detected\n")
}
# Stage 6: Generate Summary
cat("Stage 6: Generating results summary\n")
workflow_report$model_summary <- summary(fit)
workflow_report$loo_result <- loo(fit)
# Final Report
cat("\n=== Workflow Complete ===\n")
cat(sprintf("Computation Time: %.2f seconds\n",
workflow_report$computation_time))
cat(sprintf("Observations: %d\n", workflow_report$n_obs))
cat(sprintf("Convergence: %s\n",
ifelse(length(workflow_report$convergence_issues) == 0,
"Passed", "Issues detected")))
return(list(fit = fit, report = workflow_report))
}

# Key Assignments
alpha_prior <- 2
beta_prior <- 2
successes <- 15
trials <- 20
alpha_post <- alpha_prior + successes
beta_post <- beta_prior + (trials - successes)
theta_values <- seq(0, 1, length.out = 1000)
prior_density <- dbeta(theta_values, alpha_prior, beta_prior)
posterior_density <- dbeta(theta_values, alpha_post, beta_post)
posterior_mean <- alpha_post / (alpha_post + beta_post)
posterior_mode <- (alpha_post - 1) / (alpha_post + beta_post - 2)
credible_interval <- qbeta(c(0.025, 0.975), alpha_post, beta_post)
n <- 100
x2 <- rnorm(n)
y <- 2 + 1.5 * x1 - 0.8 * x2 + rnorm(n, 0, 0.5)
posterior_samples <- as.matrix(model_mcmc)
intercept_post <- posterior_samples[, "(Intercept)"]
beta1_post <- posterior_samples[, "x1"]
prob_positive <- mean(beta1_post > 0)

# End of Chapter 7