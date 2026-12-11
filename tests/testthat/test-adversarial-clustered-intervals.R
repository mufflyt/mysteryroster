# Synthetic panels only.

panel_from <- function(ids, years, values) {
  data.frame(npi = ids, year = years, state = values, stringsAsFactors = FALSE)
}

# 20 clinicians, 5 years each: each clinician either always or never matches.
clustered_dirs <- function() {
  ids <- rep(sprintf("%02d", 1:20), each = 5)
  yrs <- rep(2020:2024, times = 20)
  ref_zip <- ifelse(as.integer(ids) <= 10, "80204", "98101")
  list(
    dir = data.frame(npi = ids, year = yrs, practice_zip5 = "80204", mailing_zip5 = NA),
    ref = data.frame(npi = ids, year = yrs, reference_zip5 = ref_zip)
  )
}

testthat::test_that("concordance defaults to a clustered interval wider than row Wilson when ids repeat", {
  d <- clustered_dirs()
  auto <- attribute_geographic_concordance(d$dir, d$ref)
  naive <- attribute_geographic_concordance(d$dir, d$ref, ci_method = "wilson")
  a <- auto$mutually_exclusive[1, ]
  w <- naive$mutually_exclusive[1, ]
  testthat::expect_identical(a$ci_method, "clustered")
  testthat::expect_identical(a$n_compared, 100L)
  testthat::expect_identical(a$n_clinicians, 20L)
  testthat::expect_equal(a$pct, w$pct)
  testthat::expect_gt(a$ci_high - a$ci_low, w$ci_high - w$ci_low)
  # Perfect within-clinician correlation: effective n is 20 clinicians,
  # times the (k - 1) / k small-sample factor of the cluster variance.
  ref <- wilson_ci(9.5, 19, as_percent = TRUE)
  testthat::expect_equal(c(a$ci_low, a$ci_high), c(ref$ci_low, ref$ci_high))
  testthat::expect_true(all(auto$marginal_indicators$ci_method == "clustered"))
})

testthat::test_that("concordance keeps plain Wilson for a cross-section", {
  d <- clustered_dirs()
  one <- d$dir$year == 2020
  res <- attribute_geographic_concordance(d$dir[one, ], d$ref[d$ref$year == 2020, ])
  testthat::expect_identical(res$mutually_exclusive$ci_method[1], "wilson")
  testthat::expect_identical(res$mutually_exclusive$n_clinicians[1], 20L)
  ref <- wilson_ci(10, 20, as_percent = TRUE)
  testthat::expect_equal(res$mutually_exclusive$ci_low[1], ref$ci_low)
})

testthat::test_that("independent-looking clusters keep design effect at least 1 and bounds in [0, 100]", {
  ids <- rep(sprintf("%03d", 1:50), each = 3)
  flag <- rep(c(TRUE, FALSE, TRUE), 50)
  res <- .clustered_wilson(flag, ids)
  testthat::expect_gte(res$design_effect, 1)
  testthat::expect_true(res$ci_low >= 0 && res$ci_high <= 100 && res$ci_low <= res$ci_high)
  w <- wilson_ci(sum(flag), length(flag), as_percent = TRUE)
  testthat::expect_gte(res$ci_high - res$ci_low, w$ci_high - w$ci_low)
})

testthat::test_that("clustered helper handles degenerate inputs", {
  # All events: falls back to n clusters.
  all_yes <- .clustered_wilson(rep(TRUE, 10), rep(c("a", "b"), each = 5))
  ref <- wilson_ci(2, 2, as_percent = TRUE)
  testthat::expect_equal(c(all_yes$ci_low, all_yes$ci_high), c(ref$ci_low, ref$ci_high))
  # Zero events.
  none <- .clustered_wilson(rep(FALSE, 6), rep(c("a", "b", "c"), each = 2))
  testthat::expect_equal(none$ci_low, 0)
  # Single cluster: effective n is 1.
  one <- .clustered_wilson(c(TRUE, FALSE, TRUE), c("a", "a", "a"))
  ref1 <- wilson_ci(2 / 3, 1, as_percent = TRUE)
  testthat::expect_equal(c(one$ci_low, one$ci_high), c(ref1$ci_low, ref1$ci_high))
  # Factor clusters and NA-free logical behave like character.
  f <- .clustered_wilson(c(TRUE, FALSE, TRUE, TRUE), factor(c("x", "x", "y", "y")))
  ch <- .clustered_wilson(c(TRUE, FALSE, TRUE, TRUE), c("x", "x", "y", "y"))
  testthat::expect_equal(f, ch)
})

testthat::test_that("bad ci_method is rejected", {
  d <- clustered_dirs()
  testthat::expect_error(attribute_geographic_concordance(d$dir, d$ref, ci_method = "boot"))
  p <- panel_from(c("1", "1"), c(2020, 2021), c("CO", "NM"))
  testthat::expect_error(attribute_churn_rate(p, "state", ci_method = "boot"))
})

testthat::test_that("churn rate clusters overall interval and reports n_clinicians", {
  # 10 movers change every year, 10 stayers never: 4 transitions each.
  ids <- rep(sprintf("%02d", 1:20), each = 5)
  yrs <- rep(2020:2024, times = 20)
  vals <- ifelse(as.integer(ids) <= 10, rep(c("CO", "NM", "CO", "NM", "CO"), 20), "CO")
  p <- panel_from(ids, yrs, vals)
  auto <- attribute_churn_rate(p, "state")
  naive <- attribute_churn_rate(p, "state", ci_method = "wilson")
  testthat::expect_identical(auto$overall$ci_method, "clustered")
  testthat::expect_identical(naive$overall$ci_method, "wilson")
  testthat::expect_equal(auto$overall$n_transitions, 80L)
  testthat::expect_identical(auto$overall$n_clinicians, 20L)
  testthat::expect_equal(auto$overall$pct, naive$overall$pct)
  testthat::expect_gt(auto$overall$ci_high - auto$overall$ci_low,
                      naive$overall$ci_high - naive$overall$ci_low)
  ref <- wilson_ci(9.5, 19, as_percent = TRUE)
  testthat::expect_equal(c(auto$overall$ci_low, auto$overall$ci_high), c(ref$ci_low, ref$ci_high))
})

testthat::test_that("churn with one transition per id keeps Wilson", {
  p <- panel_from(c("1", "1", "2", "2", "3", "3"), rep(c(2020, 2021), 3), c("CO", "NM", "CO", "CO", "TX", "TX"))
  res <- attribute_churn_rate(p, "state")
  testthat::expect_identical(res$overall$ci_method, "wilson")
  ref <- wilson_ci(1, 3, as_percent = TRUE)
  testthat::expect_equal(res$overall$ci_low, ref$ci_low)
})

testthat::test_that("validity boundary gives labelled Clopper-Pearson bound: 20/20 near 0.83", {
  calls <- data.frame(stratum = "a", weight = rep(1, 20), listing_status = "confirmed_valid")
  est <- validity_estimates(listing_validity_design(calls), definitive_only = TRUE)
  testthat::expect_equal(est$ci_low, 0.8316, tolerance = 1e-4)
  testthat::expect_equal(est$ci_high, 1)
  testthat::expect_identical(est$ci_status, "boundary_clopper_pearson")
  # Matches stats::binom.test's exact interval.
  testthat::expect_equal(est$ci_low, stats::binom.test(20, 20)$conf.int[1])
  inv <- data.frame(stratum = "a", weight = rep(1, 2), listing_status = "confirmed_invalid")
  e1 <- validity_estimates(listing_validity_design(inv), definitive_only = TRUE)
  testthat::expect_equal(e1$ci_high, stats::binom.test(0, 2)$conf.int[2])
  testthat::expect_equal(e1$ci_low, 0)
})
