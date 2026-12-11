# Wilson interval for a proportion over rows nested in clusters (clinicians
# observed in several years). Rows from one clinician are correlated, so the
# row count is shrunk to an effective sample size n / deff, where deff is the
# ratio-estimator (between-cluster) variance over the binomial variance.
# When deff cannot be estimated (fewer than two clusters, or every row has the
# same value) the effective size falls back to the number of clusters, the
# conservative choice of treating each clinician as one observation.
.clustered_wilson <- function(flag, cluster, conf_level = 0.95, as_percent = TRUE) {
  flag <- as.logical(flag)
  n <- length(flag)
  cluster <- as.character(cluster)
  k <- length(unique(cluster))
  x <- sum(flag)
  p <- x / n
  if (k >= 2L && p > 0 && p < 1) {
    y <- tapply(flag, cluster, sum)
    m <- tapply(flag, cluster, length)
    v_cluster <- k / (k - 1) * sum((y - p * m)^2) / n^2
    deff <- max(1, v_cluster / (p * (1 - p) / n))
  } else {
    deff <- n / k
  }
  n_eff <- n / deff
  ci <- wilson_ci(p * n_eff, n_eff, conf_level = conf_level, as_percent = as_percent)
  list(ci_low = ci$ci_low, ci_high = ci$ci_high, design_effect = deff, n_clusters = k)
}

# Resolve "auto" to "clustered" when any id contributes more than one row.
.resolve_ci_method <- function(ci_method, ids) {
  if (ci_method != "auto") return(ci_method)
  if (anyDuplicated(ids) > 0L) "clustered" else "wilson"
}
