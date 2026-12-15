# =============================================================================
# SDOH community profiles + asthma prediction + feature importance / SHAP
# -----------------------------------------------------------------------------

#   1. Builds one county-level analysis dataset (2020-2022 averages) from
#      the air quality, asthma prevalence and ACS census files in the repo.
#   2. Clusters counties on social determinants of health (SDOH) only, with
#      k-means, to define "community profiles". Checks the choice of k
#      (silhouette, within-cluster SS) and the clusters' stability (bootstrap).
#   3. Predicts county asthma prevalence from SDOH + PM2.5 + ozone with a
#      random forest. Accuracy is measured with leave-states-out
#      cross-validation, since neighbouring counties share air and data
#      sources and random CV would overstate accuracy.
#   4. Feature importance by cluster: how much the model's error grows
#      when each variable is shuffled, computed on held-out counties.
#   5. SHAP values by cluster: each county's prediction split into
#      per-variable contributions (percentage points of asthma prevalence),
#      also computed on held-out counties, then summarised by cluster.
#   6. A supplementary check: does the PM2.5-asthma association differ by
#      profile (linear model with state fixed effects)?
#
# Notes:
#   * SHAP values are computed with a small, self-contained implementation of
#     permutation SHAP (Strumbelj & Kononenko 2014) so no SHAP package is
#     needed. The results are interventional SHAP values, the same quantity
#     that kernelshap / fastshap estimate. Contributions for each county
#     add up exactly to (its prediction - its baseline prediction).
#   * Connecticut is dropped: the census file uses CT's new planning regions
#     while the air quality file uses the old counties, so they cannot be
#     matched.
#   * County asthma prevalence here is likely CDC's model-based estimate,
#     which may itself use poverty and demographics as inputs. A high
#     importance for poverty can partly reflect that. State this when
#     presenting.
# =============================================================================

suppressPackageStartupMessages({
  library(dplyr)
  library(ranger)
  library(cluster)
})

# ---- Settings ---------------------------------------------------------------
SEED        <- 777
YEARS       <- 2020:2022   # years averaged (overlaps ACS 2020-2024)
K           <- 4           # number of SDOH clusters
K_RANGE     <- 2:8         # k values checked
N_FOLDS     <- 5           # leave-states-out CV folds
N_TREES     <- 500
N_BOOT      <- 50          # bootstrap resamples for cluster stability
N_PERM_IMP  <- 3           # repeats per feature for permutation importance
N_SHAP_PERM <- 20          # sampled feature orderings per county for SHAP (even)
N_THREADS   <- max(1, parallel::detectCores() - 1)
OUT_DIR     <- "ml_output"

set.seed(SEED)

# Find the data whether the working directory is the repo root or a subfolder
data_dir <- if (file.exists("county_air_quality_2016_2022.csv")) "." else
  if (file.exists("../county_air_quality_2016_2022.csv")) ".." else
    stop("Set the working directory to the repo root (the folder with ",
         "county_air_quality_2016_2022.csv).")
dir.create(file.path(data_dir, OUT_DIR), showWarnings = FALSE)
out_path <- function(f) file.path(data_dir, OUT_DIR, f)

section <- function(title) cat("\n", strrep("=", 75), "\n ", title, "\n",
                               strrep("=", 75), "\n", sep = "")

# Variable groups
SDOH_VARS <- c("median_age", "pct_under18", "pct_65plus", "median_income",
               "poverty_rate", "uninsured_rate", "pct_bachelors_plus",
               "log_population")
AIR_VARS  <- c("pm25_mean", "o3_mean")
FEATURES  <- c(SDOH_VARS, AIR_VARS)

# Blocks used to summarise SHAP values. Income, poverty, insurance and
# education are strongly correlated, so credit is shared among them
# somewhat arbitrarily; read the block total, not single-variable splits.
BLOCKS <- list(
  socioeconomic = c("median_income", "poverty_rate", "uninsured_rate",
                    "pct_bachelors_plus"),
  demographic   = c("median_age", "pct_under18", "pct_65plus",
                    "log_population"),
  air_quality   = AIR_VARS
)

# =============================================================================
# 1. Build the analysis dataset
# =============================================================================
section("1. Analysis dataset")

air <- read.csv(file.path(data_dir, "county_air_quality_2016_2022.csv"),
                colClasses = c(statefips = "character",
                               countyfips = "character")) |>
  filter(year %in% YEARS, !is.na(county)) |>
  mutate(GEOID = paste0(statefips, countyfips)) |>
  group_by(GEOID, state, county) |>
  summarise(pm25_mean = mean(pm25_mean_annual, na.rm = TRUE),
            o3_mean   = mean(o3_mean_annual, na.rm = TRUE),
            .groups = "drop")

asthma <- read.csv(file.path(data_dir, "county_prevalence_statistics.csv")) |>
  filter(year %in% YEARS) |>
  mutate(asthma_prev = suppressWarnings(as.numeric(annual_emt_statecounty))) |>
  group_by(state, county) |>
  summarise(asthma_prev = mean(asthma_prev, na.rm = TRUE), .groups = "drop")

census <- read.csv(file.path(data_dir, "data", "census_county_data.csv"),
                   colClasses = c(GEOID = "character",
                                  state_fips = "character",
                                  county_fips = "character")) |>
  mutate(log_population = log(total_population)) |>
  select(GEOID, all_of(setdiff(SDOH_VARS, "log_population")),
         log_population, total_population)

# Air <-> census by FIPS code; asthma has no FIPS, so join by state + name
dat_all <- air |>
  inner_join(census, by = "GEOID") |>
  inner_join(asthma, by = c("state", "county"))

dat <- dat_all |>
  filter(if_all(all_of(c(FEATURES, "asthma_prev")), ~ is.finite(.x))) |>
  arrange(GEOID)

cat("Counties with air quality data:      ", nrow(air), "\n")
cat("  ...matched to census (by FIPS):    ", nrow(inner_join(air, census, by = "GEOID")), "\n")
cat("  ...matched to asthma (by name):    ", nrow(dat_all), "\n")
cat("  ...complete on all variables:      ", nrow(dat), "\n")
cat("States (incl. DC):                   ", n_distinct(dat$state), "\n")

# =============================================================================
# 2. SDOH clustering (k-means on standardised SDOH variables only)
# =============================================================================
section("2. SDOH community profiles (k-means)")

# Air quality and asthma are deliberately left out of the clustering, so we
# can then ask how exposure and outcomes differ between profiles.
Z <- scale(dat[, SDOH_VARS])

# ---- 2a. Choosing k ---------------------------------------------------------
d_Z <- dist(Z)
k_check <- lapply(K_RANGE, function(k) {
  set.seed(SEED)
  km <- kmeans(Z, centers = k, nstart = 50, iter.max = 100)
  data.frame(k = k,
             within_ss = km$tot.withinss,
             silhouette = mean(silhouette(km$cluster, d_Z)[, "sil_width"]))
}) |> bind_rows()
cat("\nChoice of k (higher silhouette = better separated clusters):\n")
print(k_check |> mutate(across(c(within_ss, silhouette), ~ round(.x, 3))),
      row.names = FALSE)

# ---- 2b. Final clustering ---------------------------------------------------
set.seed(SEED)
km <- kmeans(Z, centers = K, nstart = 50, iter.max = 100)

# k-means labels are arbitrary. Renumber by mean poverty rate (1 = lowest)
# so the numbering is the same every time the script runs.
pov_rank <- rank(tapply(dat$poverty_rate, km$cluster, mean))
dat$cluster_id <- as.integer(pov_rank[as.character(km$cluster)])
centers_z <- km$centers[order(pov_rank), , drop = FALSE]

# Descriptive names for k = 4 (based on what each profile stands out on).
# Inspect the profile table below and edit if the data change.
name_clusters <- function(df) {
  prof <- df |> group_by(cluster_id) |>
    summarise(pov = mean(poverty_rate), old = mean(pct_65plus),
              inc = mean(median_income), .groups = "drop")
  nm <- paste("Profile", prof$cluster_id)
  if (nrow(prof) == 4) {
    picks <- c(high_pov = which.max(prof$pov), older = which.max(prof$old),
               affluent = which.max(prof$inc))
    if (!anyDuplicated(picks)) {
      nm[picks["high_pov"]] <- "High poverty, low insurance"
      nm[picks["older"]]    <- "Older, rural"
      nm[picks["affluent"]] <- "Affluent, urban"
      nm[-picks]            <- "Middle-income"
    }
  }
  setNames(nm, prof$cluster_id)
}
cluster_names <- name_clusters(dat)
dat$cluster <- factor(cluster_names[as.character(dat$cluster_id)],
                      levels = cluster_names)

profile_table <- dat |>
  group_by(cluster) |>
  summarise(n_counties = n(),
            across(all_of(c(setdiff(SDOH_VARS, "log_population"))),
                   ~ mean(.x)),
            median_population = median(total_population),
            pm25_mean = mean(pm25_mean),
            o3_mean = mean(o3_mean),
            asthma_prev = mean(asthma_prev),
            .groups = "drop")
cat("\nProfile means (SDOH used for clustering; air quality and asthma",
    "shown for comparison only):\n")
print(as.data.frame(profile_table |>
                      mutate(across(where(is.numeric), ~ round(.x, 1)))), row.names = FALSE)

sil_final <- silhouette(dat$cluster_id, d_Z)
cat("\nMean silhouette width, k =", K, ":",
    round(mean(sil_final[, "sil_width"]), 3), "\n")

# ---- 2c. Stability: bootstrap resampling ------------------------------------
# Refit k-means on bootstrap samples, assign every county to the nearest new
# centre, and compare with the original clusters using the adjusted Rand
# index (1 = identical grouping, 0 = no better than chance).
adjusted_rand <- function(a, b) {
  tab <- table(a, b)
  s  <- sum(choose(tab, 2))
  sa <- sum(choose(rowSums(tab), 2))
  sb <- sum(choose(colSums(tab), 2))
  e  <- sa * sb / choose(sum(tab), 2)
  (s - e) / ((sa + sb) / 2 - e)
}
nearest_centre <- function(X, centres) {
  d <- sapply(seq_len(nrow(centres)),
              function(j) colSums((t(X) - centres[j, ])^2))
  max.col(-d)
}
set.seed(SEED)
boot_ari <- replicate(N_BOOT, {
  idx <- sample(nrow(Z), replace = TRUE)
  kb  <- kmeans(Z[idx, ], centers = K, nstart = 10, iter.max = 100)
  adjusted_rand(dat$cluster_id, nearest_centre(Z, kb$centers))
})
cat("Bootstrap stability (adjusted Rand index over", N_BOOT, "resamples):",
    "median", round(median(boot_ari), 2),
    "| 10th-90th pct", paste(round(quantile(boot_ari, c(.1, .9)), 2),
                             collapse = "-"), "\n")

# =============================================================================
# 3. Asthma prediction: random forest, leave-states-out cross-validation
# =============================================================================
section("3. Predicting county asthma prevalence")

# Whole states are held out together, so the model is always tested on
# states it never saw.
set.seed(SEED)
states <- sort(unique(dat$state))
state_fold <- setNames(sample(rep(seq_len(N_FOLDS), length.out = length(states))),
                       states)
dat$fold <- unname(state_fold[dat$state])

rf_formula <- reformulate(FEATURES, response = "asthma_prev")
fit_rf <- function(d) {
  ranger(rf_formula, data = d, num.trees = N_TREES, mtry = 5,
         min.node.size = 5, num.threads = N_THREADS, seed = SEED)
}
predict_rf <- function(model, newdata) {
  predict(model, data = newdata, num.threads = N_THREADS)$predictions
}

# Permutation importance on held-out rows, kept per county so it can be
# summarised by cluster: increase in squared error when one feature is
# shuffled across the held-out counties.
perm_importance_rows <- function(model, test) {
  base_err <- (test$asthma_prev - predict_rf(model, test))^2
  sapply(FEATURES, function(v) {
    rowMeans(replicate(N_PERM_IMP, {
      shuffled <- test
      shuffled[[v]] <- sample(shuffled[[v]])
      (test$asthma_prev - predict_rf(model, shuffled))^2 - base_err
    }))
  })
}

# Permutation SHAP (interventional), vectorised over counties.
# For each county x and each sampled feature ordering, start from a
# background county b and switch features from b's values to x's values one
# at a time in that order; each feature's SHAP value is the average change in
# prediction at the moment it is switched. Orderings are drawn in antithetic
# pairs (an ordering and its reverse), which reduces noise.
permutation_shap <- function(model, X, background, n_perm = N_SHAP_PERM) {
  X <- as.matrix(X[, FEATURES]); B <- as.matrix(background[, FEATURES])
  n <- nrow(X); p <- ncol(X)
  phi <- matrix(0, n, p, dimnames = list(NULL, FEATURES))
  base <- numeric(n)
  for (m in seq_len(n_perm / 2)) {
    # rank_mat[i, j] = position of feature j in county i's ordering
    rank_mat <- t(replicate(n, sample.int(p)))
    b_rows   <- B[sample(nrow(B), n, replace = TRUE), , drop = FALSE]
    for (R in list(rank_mat, p + 1 - rank_mat)) {
      # Hybrid rows: after k switches, features ranked <= k take x's value
      hybrids <- do.call(rbind, lapply(0:p, function(k)
        ifelse(R <= k, X, b_rows)))
      colnames(hybrids) <- FEATURES
      preds <- matrix(predict_rf(model, as.data.frame(hybrids)), n, p + 1)
      # Change in prediction when feature j is switched (step R[i, j])
      idx_before <- cbind(rep(seq_len(n), p), as.vector(R))
      idx_after  <- cbind(rep(seq_len(n), p), as.vector(R) + 1)
      phi  <- phi + matrix(preds[idx_after] - preds[idx_before], n, p)
      base <- base + preds[, 1]
    }
  }
  list(shap = phi / n_perm, baseline = base / n_perm)
}

# ---- Cross-validation loop --------------------------------------------------
n <- nrow(dat)
pred_rf <- pred_lm <- numeric(n)
imp_rows  <- matrix(NA_real_, n, length(FEATURES),
                    dimnames = list(NULL, FEATURES))
shap_rows <- imp_rows
shap_base <- numeric(n)

t0 <- Sys.time()
for (f in seq_len(N_FOLDS)) {
  test_i  <- which(dat$fold == f)
  train   <- dat[-test_i, ]
  test    <- dat[test_i, ]
  
  rf <- fit_rf(train)
  pred_rf[test_i] <- predict_rf(rf, test)
  pred_lm[test_i] <- predict(lm(rf_formula, data = train), newdata = test)
  
  set.seed(SEED + f)
  imp_rows[test_i, ] <- perm_importance_rows(rf, test)
  
  set.seed(SEED + 100 + f)
  bg <- train[sample(nrow(train), min(200, nrow(train))), ]
  sh <- permutation_shap(rf, test, bg)
  shap_rows[test_i, ] <- sh$shap
  shap_base[test_i]   <- sh$baseline
  
  cat(sprintf("  fold %d/%d done: %d test counties from %d states (%.0fs)\n",
              f, N_FOLDS, length(test_i), n_distinct(test$state),
              as.numeric(difftime(Sys.time(), t0, units = "secs"))))
}

# ---- Accuracy ---------------------------------------------------------------
metrics <- function(y, yhat) {
  c(R2   = 1 - sum((y - yhat)^2) / sum((y - mean(y))^2),
    RMSE = sqrt(mean((y - yhat)^2)),
    MAE  = mean(abs(y - yhat)))
}
accuracy <- rbind(
  `Random forest`     = metrics(dat$asthma_prev, pred_rf),
  `Linear regression` = metrics(dat$asthma_prev, pred_lm),
  `Predict the mean`  = metrics(dat$asthma_prev,
                                rep(mean(dat$asthma_prev), n))
)
cat("\nLeave-states-out accuracy (asthma prevalence, percentage points):\n")
print(round(accuracy, 3))

accuracy_by_cluster <- dat |>
  mutate(pred = pred_rf) |>
  group_by(cluster) |>
  summarise(n = n(),
            RMSE = sqrt(mean((asthma_prev - pred)^2)),
            MAE = mean(abs(asthma_prev - pred)),
            mean_observed = mean(asthma_prev),
            mean_predicted = mean(pred),
            .groups = "drop")
cat("\nRandom forest error by profile:\n")
print(as.data.frame(accuracy_by_cluster |>
                      mutate(across(where(is.double), ~ round(.x, 3)))), row.names = FALSE)

# Final model on all counties (for the dashboard and for ranger's own
# overall permutation importance)
rf_final <- ranger(rf_formula, data = dat, num.trees = N_TREES, mtry = 5,
                   min.node.size = 5, importance = "permutation",
                   num.threads = N_THREADS, seed = SEED)
cat("\nFinal model out-of-bag R2 (random rows, optimistic):",
    round(rf_final$r.squared, 3), "\n")

# =============================================================================
# 4. Feature importance by cluster
# =============================================================================
section("4. Permutation feature importance (held-out counties)")

# Increase in mean squared error when the feature is shuffled. Larger =
# the model relies on it more for that group of counties.
importance_by_cluster <- as.data.frame(imp_rows) |>
  mutate(cluster = dat$cluster) |>
  group_by(cluster) |>
  summarise(across(all_of(FEATURES), mean), .groups = "drop")
importance_overall <- colMeans(imp_rows)

imp_table <- rbind(
  data.frame(cluster = "All counties", t(importance_overall), check.names = FALSE),
  as.data.frame(importance_by_cluster, check.names = FALSE)
)
cat("Increase in MSE when each feature is shuffled (rows = profile):\n")
imp_print <- imp_table
imp_print[FEATURES] <- round(imp_print[FEATURES], 3)
print(t(`colnames<-`(as.matrix(imp_print[FEATURES]), FEATURES)) |>
        `colnames<-`(imp_print$cluster))

cat("\nRanking within each profile (1 = most important):\n")
rank_table <- sapply(split(imp_table[FEATURES], imp_table$cluster),
                     function(r) rank(-unlist(r), ties.method = "min"))
print(rank_table[, imp_table$cluster])

# =============================================================================
# 5. SHAP values by cluster
# =============================================================================
section("5. SHAP values (held-out counties)")

# Sanity check: contributions add up to prediction - baseline for each county
add_up_error <- max(abs(rowSums(shap_rows) - (pred_rf - shap_base)))
cat("Additivity check (should be ~0):", signif(add_up_error, 3), "\n")
cat("Average baseline prediction:", round(mean(shap_base), 2),
    "% | average observed:", round(mean(dat$asthma_prev), 2), "%\n")

shap_df <- as.data.frame(shap_rows) |> mutate(cluster = dat$cluster)
for (b in names(BLOCKS)) shap_df[[paste0("block_", b)]] <-
  rowSums(shap_rows[, BLOCKS[[b]], drop = FALSE])

# Mean SHAP: direction. Does this variable push predicted asthma up (+) or
# down (-) for counties in the profile, in percentage points?
shap_mean_by_cluster <- shap_df |>
  group_by(cluster) |>
  summarise(across(c(all_of(FEATURES), starts_with("block_")), mean),
            .groups = "drop")
# Mean |SHAP|: magnitude. How much does the variable move predictions for
# counties in the profile, in either direction?
shap_abs_by_cluster <- shap_df |>
  group_by(cluster) |>
  summarise(across(c(all_of(FEATURES), starts_with("block_")),
                   ~ mean(abs(.x))), .groups = "drop")

show_by_cluster <- function(tab, digits = 3) {
  m <- t(as.matrix(tab[, -1])); colnames(m) <- as.character(tab$cluster)
  print(round(m, digits))
}
cat("\nMean SHAP by profile (direction; percentage points of asthma):\n")
show_by_cluster(shap_mean_by_cluster)
cat("\nMean |SHAP| by profile (magnitude; percentage points of asthma):\n")
show_by_cluster(shap_abs_by_cluster)

block_share <- shap_abs_by_cluster |>
  transmute(cluster,
            share_socioeconomic = block_socioeconomic,
            share_demographic   = block_demographic,
            share_air_quality   = block_air_quality) |>
  mutate(total = share_socioeconomic + share_demographic + share_air_quality,
         across(starts_with("share_"), ~ .x / total)) |>
  select(-total)
cat("\nShare of total |SHAP| by block (how the model explains each profile):\n")
print(as.data.frame(block_share |>
                      mutate(across(where(is.numeric), ~ round(.x, 2)))), row.names = FALSE)

# =============================================================================
# 6. Supplementary: does the PM2.5-asthma association differ by profile?
# =============================================================================
section("6. Supplementary: PM2.5-asthma association by profile")

# Linear models with state fixed effects (compares counties within the same
# state). Association, not causal effect.
m_main  <- lm(asthma_prev ~ pm25_mean + o3_mean + cluster + factor(state),
              data = dat)
m_inter <- lm(asthma_prev ~ pm25_mean * cluster + o3_mean + factor(state),
              data = dat)
inter_test <- anova(m_main, m_inter)
cat("F-test, PM2.5 x profile interaction: F =",
    round(inter_test$F[2], 2), ", p =", signif(inter_test$`Pr(>F)`[2], 3), "\n\n")

pm25_by_cluster <- lapply(levels(dat$cluster), function(cl) {
  fit <- lm(asthma_prev ~ pm25_mean + o3_mean + factor(state),
            data = filter(dat, cluster == cl))
  ci <- confint(fit)["pm25_mean", ]
  data.frame(cluster = cl, n = nobs(fit),
             pm25_coef = coef(fit)[["pm25_mean"]],
             ci_low = ci[[1]], ci_high = ci[[2]])
}) |> bind_rows()
cat("Change in asthma prevalence (pct points) per 1 ug/m3 PM2.5:\n")
print(pm25_by_cluster |> mutate(across(where(is.double), ~ round(.x, 3))),
      row.names = FALSE)

# =============================================================================
# 7. Save results for the dashboard
# =============================================================================
section("7. Saving results")

county_results <- dat |>
  select(GEOID, state, county, cluster_id, cluster, fold,
         all_of(FEATURES), total_population, asthma_prev) |>
  mutate(asthma_pred_cv = pred_rf,
         shap_baseline  = shap_base) |>
  bind_cols(as.data.frame(shap_rows) |>
              rename_with(~ paste0("shap_", .x)))

write.csv(county_results,        out_path("county_results.csv"),        row.names = FALSE)
write.csv(profile_table,         out_path("cluster_profiles.csv"),      row.names = FALSE)
write.csv(k_check,               out_path("cluster_k_selection.csv"),   row.names = FALSE)
write.csv(imp_table,             out_path("importance_by_cluster.csv"), row.names = FALSE)
write.csv(shap_mean_by_cluster,  out_path("shap_mean_by_cluster.csv"),  row.names = FALSE)
write.csv(shap_abs_by_cluster,   out_path("shap_abs_by_cluster.csv"),   row.names = FALSE)
write.csv(pm25_by_cluster,       out_path("pm25_assoc_by_cluster.csv"), row.names = FALSE)

saveRDS(list(
  settings = list(seed = SEED, years = YEARS, k = K, n_folds = N_FOLDS,
                  n_trees = N_TREES, n_shap_perm = N_SHAP_PERM),
  features = FEATURES, sdoh_vars = SDOH_VARS, blocks = BLOCKS,
  county_results = county_results,
  cluster_centers_z = centers_z,
  scaling = list(center = attr(Z, "scaled:center"),
                 scale = attr(Z, "scaled:scale")),
  k_selection = k_check, bootstrap_ari = boot_ari,
  profiles = profile_table,
  accuracy = accuracy, accuracy_by_cluster = accuracy_by_cluster,
  importance_by_cluster = imp_table,
  importance_ranger = rf_final$variable.importance,
  shap_mean_by_cluster = shap_mean_by_cluster,
  shap_abs_by_cluster = shap_abs_by_cluster,
  block_share = block_share,
  pm25_by_cluster = pm25_by_cluster,
  rf_final = rf_final
), out_path("ml_results.rds"))

cat("Saved CSVs and ml_results.rds to", file.path(data_dir, OUT_DIR), "\n")
cat("Total run time:",
    round(as.numeric(difftime(Sys.time(), t0, units = "mins")), 1), "min\n")
