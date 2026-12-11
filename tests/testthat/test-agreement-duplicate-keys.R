# Synthetic sources: NPI "1" appears twice in nppes for 2024 (a row-level
# duplicate that would inflate agreement counts if merged).
dup_src <- list(
  nppes = data.frame(npi = c("1", "1", "2"), year = 2024, state = c("CO", "NM", "CO")),
  board = data.frame(npi = c("1", "2"), year = 2024, state = c("CO", "CO"))
)
clean_src <- list(
  nppes = data.frame(npi = c("1", "2"), year = 2024, state = c("CO", "CO")),
  board = data.frame(npi = c("1", "2"), year = 2024, state = c("CO", "NM"))
)

test_that("attribute_agreement errors on duplicate (id, year), naming examples and the set alternative", {
  expect_error(attribute_agreement(dup_src, "state"), "id=1 year=2024")
  expect_error(attribute_agreement(dup_src, "state"), "attribute_set_agreement")
  # duplicate in the second source too
  expect_error(attribute_agreement(rev(dup_src), "state"), "source=nppes")
})

test_that("attribute_agreement still runs on unique keys: one row per entity", {
  ag <- attribute_agreement(clean_src, "state")
  expect_equal(nrow(ag), 2)
  expect_equal(sum(ag$agree), 1)
})

test_that("same id in different years is not a duplicate", {
  s <- list(a = data.frame(npi = c("1", "1"), year = c(2023, 2024), state = "CO"),
            b = data.frame(npi = c("1", "1"), year = c(2023, 2024), state = "CO"))
  expect_equal(nrow(attribute_agreement(s, "state")), 2)
})

test_that("a duplicate whose value is missing is dropped before the check", {
  s <- clean_src
  s$nppes <- rbind(s$nppes, data.frame(npi = "1", year = 2024, state = NA))
  expect_equal(nrow(attribute_agreement(s, "state")), 2)
})

test_that("whitespace-padded ids collide after trimming", {
  s <- clean_src
  s$nppes <- rbind(s$nppes, data.frame(npi = " 1 ", year = 2024, state = "TX"))
  expect_error(attribute_agreement(s, "state"), "per row, not per entity")
})

test_that("multi-valued attributes still work through attribute_set_agreement", {
  expect_s3_class(attribute_set_agreement(dup_src, "state"), "data.frame")
})

test_that("consensus tier and odd-one-out refuse a source voting twice", {
  s3 <- c(dup_src, list(dea = data.frame(npi = c("1", "2"), year = 2024, state = "CO")))
  expect_error(attribute_consensus_tier(s3, "state"), "attribute_consensus_tier: 1 \\(source, id, year\\)")
  expect_error(attribute_odd_one_out(s3, "state"), "attribute_odd_one_out")
  ok <- c(clean_src, list(dea = data.frame(npi = c("1", "2"), year = 2024, state = "CO")))
  expect_equal(nrow(attribute_consensus_tier(ok, "state")), 2)
})

test_that("attribute_agreement_by_covariate refuses duplicate ids in any input", {
  a <- data.frame(npi = c("1", "2"), state = c("CO", "CO"))
  b <- data.frame(npi = c("1", "2"), state = c("CO", "NM"))
  cv <- data.frame(npi = c("1", "2"), rural = c("yes", "no"))
  expect_error(attribute_agreement_by_covariate(rbind(a, a[1, ]), b, cv, "state", "rural"), "source=source_a id=1")
  expect_error(attribute_agreement_by_covariate(a, rbind(b, b[1, ]), cv, "state", "rural"), "source_b")
  expect_error(attribute_agreement_by_covariate(a, b, rbind(cv, cv[1, ]), "state", "rural"), "covariate_df")
  expect_s3_class(attribute_agreement_by_covariate(a, b, cv, "state", "rural"), "data.frame")
})
