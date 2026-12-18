## ----eval = FALSE, cran_install-----------------------------------------------
# install.packages("guess")

## ----eval = FALSE, install----------------------------------------------------
# # install.packages("devtools") # nolint
# library(devtools)
# # devtools::install_github("soodoku/guess") # nolint

## ----stndcor------------------------------------------------------------------
# Load library
library(guess)

# Generate some data without DK
pre_test <- data.frame(item1 = c(1, 0, 0, 1, 0), item2 = c(1, NA, 0, 1, 0))
pst_test <- pre_test + cbind(c(0, 1, 1, 0, 0), c(0, 1, 0, 0, 1))
lucky <- rep(.25, 2)

# Unadjusted Effect
# Treating missing responses as ignorance
pre_ignorance <- replace(pre_test, is.na(pre_test), 0)
pst_ignorance <- replace(pst_test, is.na(pst_test), 0)
colMeans(pst_ignorance - pre_ignorance)

# MCAR
colMeans(pst_test - pre_test, na.rm = TRUE)

# Adjusted Effect
stnd_cor(pre_test, pst_test, lucky)

## ----count-transitions--------------------------------------------------------
# Without Don't Know
pre_test_var <- c(1, 0, 0, 1, 0, 1, 0)
pst_test_var <- c(1, 0, 1, 1, 0, 1, 1)
count_transitions(pre_test_var, pst_test_var)

# With Don't Know
pre_test_var <- c(1, 0, NA, 1, "d", "d", 0, 1, 0)
pst_test_var <- c(1, 0, 1, "d", 1, 0, 1, 1, "d")
count_transitions(pre_test_var, pst_test_var)

## ----guesstimate--------------------------------------------------------------
# Create example data for demonstration
set.seed(123)
nitems <- 10 # Number of knowledge questions
npeople <- 100 # Number of respondents

# Generate simulated pre-test and post-test responses (0=incorrect, 1=correct)
pre_test <- as.data.frame(replicate(nitems, rbinom(npeople, 1, 0.4)))
post_test <- as.data.frame(replicate(nitems, rbinom(npeople, 1, 0.6)))
names(pre_test) <- names(post_test) <- paste0("item", seq_len(nitems))

transmatrix <- count_item_transitions(pre_test, post_test)

res <- fit_item_lca_counts(transmatrix)

round(res$params[, 1:4], 3)

round(res$learning[1:4], 3)

# LCA Correction with Don't Know responses
# Generate data with Don't Know responses (coded as "d")
pre_test_dk <- as.data.frame(replicate(
  nitems, sample(c("0", "1", "d"), npeople, replace = TRUE, prob = c(0.5, 0.35, 0.15))
))
post_test_dk <- as.data.frame(replicate(
  nitems, sample(c("0", "1", "d"), npeople, replace = TRUE, prob = c(0.4, 0.45, 0.15))
))
names(pre_test_dk) <- names(post_test_dk) <- paste0("item", seq_len(nitems))

transmatrix <- count_item_transitions(pre_test_dk, post_test_dk)
res_dk <- fit_item_lca_counts(transmatrix)

round(res_dk$params[, 1:4], 3)

round(res_dk$learning[1:4], 3)

## ----grp_adjust---------------------------------------------------------------
pre_test_var <- data.frame(
  item = c(1, 0, 1, 1, 0, "d", "d", 0, 1, NA, 0, 1, 1, 1, 1, 0, 0, "d", 0, 0)
)
pst_test_var <- data.frame(
  item = c(1, 0, NA, 1, "d", 1, 0, 1, 1, "d", 1, 1, 1, 0, 1, 1, 0, 1, 1, 0)
)
grp <- c(rep(1, 10), rep(0, 10))

group_adj(
  pre_test_var, pst_test_var,
  guessing_probability = 0, knowledge_given_dont_know = 0
)$mean_learning
group_adj(
  pre_test_var, pst_test_var,
  guessing_probability = .25, knowledge_given_dont_know = 0
)$mean_learning
stnd_cor(pre_test_var, pst_test_var, guessing_probability = .25)$learn

grp0_raw <- group_adj(
  subset(pre_test_var, grp == 0), subset(pst_test_var, grp == 0),
  guessing_probability = 0, knowledge_given_dont_know = 0
)$mean_learning
grp1_raw <- group_adj(
  subset(pre_test_var, grp == 1), subset(pst_test_var, grp == 1),
  guessing_probability = 0, knowledge_given_dont_know = 0
)$mean_learning

grp0_adj <- group_adj(
  subset(pre_test_var, grp == 0), subset(pst_test_var, grp == 0),
  guessing_probability = .25, knowledge_given_dont_know = 0
)$mean_learning
grp1_adj <- group_adj(
  subset(pre_test_var, grp == 1), subset(pst_test_var, grp == 1),
  guessing_probability = .25, knowledge_given_dont_know = 0
)$mean_learning

grp0_raw - grp1_raw
grp0_adj - grp1_adj

## ----lca_err------------------------------------------------------------------
# Raw: standard error of the mean pre/post difference
change <- post_test - pre_test
sapply(change, function(x) sd(x) / sqrt(length(x)))

# LCA model, bootstrapped over respondents
lca_stnd_err <- lca_se(pre_test, post_test, n_resamples = 10, seed = 123)
round(lca_stnd_err$learning_standard_error, 3)

lca_dk_stnd_err <- lca_se(pre_test_dk, post_test_dk, n_resamples = 10, seed = 123)
round(lca_dk_stnd_err$learning_standard_error, 3)

## ----fit_lca------------------------------------------------------------------
fit <- assess_item_lca_fit(res, pre_test, post_test)

print(fit$statistics)

fit <- assess_item_lca_fit(res_dk, pre_test_dk, post_test_dk)

print(fit$statistics)

## ----model_criticism----------------------------------------------------------
# Generate data
set.seed(42)
nitems <- 10
npeople <- 200

pre_test <- as.data.frame(replicate(nitems, rbinom(npeople, 1, 0.4)))
post_test <- as.data.frame(
  pmin(as.matrix(pre_test) + replicate(nitems, rbinom(npeople, 1, 0.25)), 1)
)
names(pre_test) <- names(post_test) <- paste0("item", 1:nitems)

# Fit model using convenience wrapper
fit <- fit_item_lca(pre_test, post_test)

# Or equivalently:
# transmatrix <- count_item_transitions(pre_test, post_test) # nolint
# fit <- fit_item_lca_counts(transmatrix) # nolint

## ----score_item_lca-----------------------------------------------------------
transmatrix <- count_item_transitions(pre_test, post_test)
score <- score_item_lca(fit, transmatrix)

score$perplexity
score$item_scores

## ----score_individual_lca-----------------------------------------------------
individual_score <- score_individual_lca(fit, pre_test, post_test)

individual_score$perplexity
hist(
  individual_score$individual_scores$perplexity,
  main = "Distribution of Individual Perplexity"
)

## ----cv_individual_lca--------------------------------------------------------
cv_result <- cv_individual_lca(pre_test, post_test, k = 5, seed = 123)

cv_result$perplexity # Held-out perplexity
cv_result$fold_results # Per-fold details

## ----simulate_lca-------------------------------------------------------------
# Simulate data with known learning rate of 30%
sim <- simulate_lca(
  n = 500, # 500 individuals
  n_items = 2, # 2 test items
  gg = 0.35, # 35% in guess->guess (stable ignorance)
  gk = 0.30, # 30% in guess->know (LEARNED)
  kk = 0.35, # 35% in know->know (stable knowledge)
  gamma = 0.25, # 25% chance of guessing correctly
  seed = 123
)

# Fit model and check recovery
fit <- fit_item_lca(sim$pre, sim$post)
fit$params["gk", ] # Should be close to 0.30 (true learning rate)

## ----simulate_dk--------------------------------------------------------------
# Simulate DK data with known parameters
sim_dk <- simulate_lca_dk(
  n = 500,
  n_items = 1,
  gg = 0.25, gk = 0.15, gd = 0.10,
  kk = 0.20, dg = 0.10, dk = 0.10,
  dd = 0.10, gamma = 0.25,
  seed = 456
)

# Fit DK model
dk_fit <- fit_item_lca(sim_dk$pre, sim_dk$post)
dk_fit$params["gk", ] # Should be close to 0.15

## ----validate_recovery--------------------------------------------------------
# Run 100 simulations to assess parameter recovery
results <- validate_recovery(
  true_params = c(gg = 0.35, gk = 0.30, kk = 0.35, gamma = 0.25),
  n = 500, # Sample size per simulation
  n_items = 2, # Number of items
  n_sims = 100, # Number of simulations
  seed = 789
)

# View results
# Bias, RMSE, and Monte Carlo SD for each parameter, averaged across items
print(results)

## ----sample_size_effect-------------------------------------------------------
# Compare parameter recovery across sample sizes
sample_sizes <- c(100, 250, 500, 1000)
true_params <- c(gg = 0.35, gk = 0.30, kk = 0.35, gamma = 0.25)

results_by_n <- lapply(sample_sizes, function(n) {
  validate_recovery(true_params, n = n, n_items = 2, n_sims = 100, seed = 123)
})

# Combine into summary table
efficiency_table <- do.call(rbind, lapply(seq_along(sample_sizes), function(i) {
  r <- results_by_n[[i]]
  data.frame(
    n = sample_sizes[i],
    parameter = r$parameter,
    bias = round(r$bias, 4),
    rmse = round(r$rmse, 4),
    sd = round(r$estimate_sd, 4)
  )
}))

# Display results for the learning parameter (gk)
gk_results <- efficiency_table[efficiency_table$parameter == "gk", ]
print(gk_results)

## ----sample_size_ratio--------------------------------------------------------
round(gk_results$rmse[gk_results$n == 500] / gk_results$rmse[gk_results$n == 1000], 2)

## ----items_effect-------------------------------------------------------------
# Compare recovery with varying number of items
n_items_values <- c(1, 2, 5, 10)
true_params <- c(gg = 0.35, gk = 0.30, kk = 0.35, gamma = 0.25)

results_by_items <- lapply(n_items_values, function(ni) {
  validate_recovery(true_params, n = 500, n_items = ni, n_sims = 50, seed = 456)
})

# Combine results
items_table <- do.call(rbind, lapply(seq_along(n_items_values), function(i) {
  r <- results_by_items[[i]]
  data.frame(
    n_items = n_items_values[i],
    parameter = r$parameter,
    rmse = round(r$rmse, 4),
    sd = round(r$estimate_sd, 4)
  )
}))

# Show gamma results (most affected by number of items)
gamma_results <- items_table[items_table$parameter == "gamma", ]
print(gamma_results)

## ----parameter_scenarios------------------------------------------------------
# Test different true parameter configurations
scenarios <- list(
  balanced = c(gg = 0.35, gk = 0.30, kk = 0.35, gamma = 0.25),
  high_learning = c(gg = 0.20, gk = 0.50, kk = 0.30, gamma = 0.25),
  low_learning = c(gg = 0.50, gk = 0.10, kk = 0.40, gamma = 0.25),
  high_guessing = c(gg = 0.35, gk = 0.30, kk = 0.35, gamma = 0.40)
)

scenario_results <- lapply(scenarios, function(params) {
  validate_recovery(params, n = 500, n_items = 2, n_sims = 50, seed = 789)
})

# Compare learning (gk) recovery across scenarios
gk_comparison <- data.frame(
  scenario = names(scenarios),
  true_gk = sapply(scenarios, function(p) p["gk"]),
  bias = sapply(scenario_results, function(r) round(r$bias[r$parameter == "gk"], 4)),
  rmse = sapply(scenario_results, function(r) round(r$rmse[r$parameter == "gk"], 4)),
  sd = sapply(scenario_results, function(r) round(r$estimate_sd[r$parameter == "gk"], 4))
)
print(gk_comparison)

