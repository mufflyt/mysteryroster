# NPI, credential, state and ZIP cleaning delegate to mysterynpi and
# mufflyaccess, and every path in the package keys the same input the same
# way. 1234567893 is the CMS documentation example NPI, not a real person.

norm <- function(x, k) normalize_directory_attribute(x, k)

# ---- npi10 ------------------------------------------------------------------

test_that("npi10 parses float exports and rejects wrong lengths without padding", {
  res <- norm(c("1234567893.0", " 1234567893 ", "1234567893.00",
                "123456789", "12345678930", "1234567890", NA, ""), "npi10")
  expect_identical(res$normalized_value[1:3], rep("1234567893", 3))
  expect_true(all(res$format_valid[1:3]))
  expect_identical(res$validation_status[4:6], rep("invalid_npi_luhn", 3))
  expect_true(all(is.na(res$normalized_value[4:6])))
  expect_identical(res$validation_status[7:8], rep("missing_or_blank", 2))
})

test_that("npi10 agrees with mufflyaccess::canon_npi plus npi_luhn_ok", {
  x <- c("1234567893.0", "1234567893", "1234-567-893", "123456789",
         "12345678930", "1234567890", "1234567893.5", "1.234567893e9", "abc")
  canon <- mufflyaccess::canon_npi(x, verbose = FALSE)
  expected <- ifelse(!is.na(canon) & mysterynpi::npi_luhn_ok(canon), canon, NA)
  expect_identical(norm(x, "npi10")$normalized_value, expected)
})

test_that("deduplicate_roster collapses a float NPI onto the integer NPI", {
  roster <- data.frame(
    npi = c("1234567893.0", "1234567893", " 1234567893 ", "123456789", "987"),
    name = "Synthetic Clinic"
  )
  out <- deduplicate_roster(roster, key_cols = "name", npi_col = "npi")
  # the three spellings of one NPI are one row; the two unparseable NPIs stay
  # distinct from it and from each other
  expect_identical(out$counts$output_rows, 3L)
  expect_identical(out$counts$duplicate_groups, 1L)
})

# ---- credential_token -------------------------------------------------------

test_that("credential_token reads degrees as tokens through mysterynpi", {
  x <- c("M.D.", "M. D.", "MD", "md", "MD, PhD", "DO", "D.O.", "PA-C", "NP",
         "CNM", "FNP-C, MSN", "CNM (formerly MD)")
  res <- norm(x, "credential_token")
  expect_identical(res$normalized_value, c(
    "MD", "MD", "MD", "MD", "MD", "DO", "DO", "PA", "NP", "CNM", "FNP;MSN", "CNM"
  ))
  expect_true(all(res$format_valid))
})

test_that("credential_token rejects words that only suggest a credential", {
  res <- norm(c("MEDICAL DIRECTOR", "PHD", "FACNM", "OSTEOPATHIC", "x"), "credential_token")
  expect_false(any(res$format_valid))
  expect_true(all(res$validation_status == "invalid_credential_token"))
})

test_that("credential_token physician verdict matches mysterynpi::physician_degree", {
  x <- c("M.D.", "M. D.", "MD, PhD", "DO", "PA-C", "NP", "MEDICAL DIRECTOR",
         "CNM", "MBBS", "PHARMD")
  tok <- strsplit(norm(x, "credential_token")$normalized_value, ";", fixed = TRUE)
  has_degree <- vapply(tok, function(t) any(t %in% c("MD", "DO")), logical(1))
  expect_identical(has_degree, !is.na(mysterynpi::physician_degree(x)))
})

# ---- state_postal and the state key -----------------------------------------

test_that("state_postal maps full names and postal codes through mufflyaccess", {
  x <- c("Colorado", "colorado ", "CO", "co", "U.S. Virgin Islands",
         "District of Columbia", "AE", "junk", "Washington DC", NA, "")
  res <- norm(x, "state_postal")
  expect_identical(res$normalized_value, c(
    "CO", "CO", "CO", "CO", "VI", "DC", "AE", NA, "DC", NA, NA
  ))
  # mufflyaccess >= 0.17.0 maps "Washington DC" to DC; unmapped text stays invalid
  expect_identical(res$validation_status[8:9], c("invalid_state_postal", "valid"))
})

test_that("state_postal and every internal state key agree", {
  x <- c("Colorado", "colorado ", "CO", "Wyoming", "WY", "junk", "PR", "Puerto Rico")
  expect_identical(norm(x, "state_postal")$normalized_value,
                   .state_key(x, keep_unmapped = FALSE))
  # internal keys keep unmappable text rather than dropping the row
  expect_identical(.state_key(" junk "), "JUNK")
})

test_that("a name and a postal code are one state in mover and fusion analyses", {
  panel <- data.frame(npi = "1", year = 2021:2024,
                      state = c("CO", "Colorado", "colorado ", "CO"))
  ms <- attribute_mover_stayer_transition_matrix(panel)
  expect_identical(ms$clinicians$n_unique_states, 1L)
  expect_identical(ms$clinicians$n_transitions, 0L)

  s1 <- data.frame(npi = "1", year = 2026, state = "Colorado", zip5 = "80204")
  s2 <- data.frame(npi = "1", year = 2026, state = "CO", zip5 = "98101")
  hf <- attribute_hierarchical_truth_fusion(list(a = s1, b = s2))
  expect_identical(hf$entities$finest_resolved_grain, "state")
  expect_identical(hf$entities$finest_resolved_value, "CO")
})

# ---- ZIP --------------------------------------------------------------------

zip_cases <- list(
  "2134-5678" = "02134", "02134-5678" = "02134", "2134" = "02134",
  "02134" = "02134", "021" = NA, "21" = NA, "ABCDE" = NA, "00000" = NA,
  "80202 1234" = "80202", "802021234" = "80202", "21345678" = "02134",
  "2134.0" = "02134", "1.2e5" = NA, "3035550199" = NA,
  # 3 digits are kept only when the padded ZIP is real: Puerto Rico ZIPs
  # lose two zeros in a numeric round-trip, "021" would become "00021"
  "601" = "00601", "6011234" = "00601", "499" = NA
)

test_that("zip5 follows the documented padding and ZIP+4 policy", {
  x <- names(zip_cases)
  expect_identical(norm(x, "zip5")$normalized_value,
                   unname(vapply(zip_cases, as.character, character(1))))
  expect_identical(.zip5_clean(2134), "02134")
  expect_identical(.zip5_clean(2134L), "02134")
  expect_identical(.zip5_clean(NA), NA_character_)
})

test_that("the zip5 normalizer and the shared ZIP key agree on every input", {
  x <- c(names(zip_cases), "  80202  ", "", NA, "80202-", "-80202", "99951", "00501")
  expect_identical(norm(x, "zip5")$normalized_value, .zip5_clean(x))
})

zip_links <- function(zips, states = "CO") {
  ind <- data.frame(npi = "1", year = 2019, enrollment_id = "I1")
  reass <- data.frame(npi = "1", year = 2019, enrollment_id = "G1")
  loc <- data.frame(year = 2019, enrollment_id = "G1",
                    location_id = paste0("L", seq_along(zips)),
                    practice_city = "BOSTON", practice_state = states,
                    practice_zip5 = zips)
  suppressMessages(attribute_enrollment_locations(ind, reass, loc)$links)
}

test_that("enrollment ZIP counts treat ZIP+4 and a dropped zero as one ZIP", {
  links <- zip_links(c("2134-5678", "02134", "2134"), c("MA", "Massachusetts", "ma"))
  topo <- attribute_billing_group_topology(links)
  expect_identical(topo$groups$n_unique_zip5, 1L)
  expect_identical(topo$groups$n_unique_states, 1L)

  card <- attribute_enrollment_cardinality_audit(links)
  expect_identical(card$n_rows_or_pairs[card$aggregation_level == "distinct_id_zip5"], 1L)
  expect_identical(card$n_rows_or_pairs[card$aggregation_level == "distinct_id_state"], 1L)

  spec <- attribute_location_specificity(links)
  expect_identical(spec$clinicians$n_unique_zip5, 1L)
  expect_identical(spec$clinicians$n_unique_states, 1L)
})

test_that("concordance, distance and fusion key messy ZIPs like clean ones", {
  messy <- c("2134-5678", "2134", "02134-5678")
  clean <- rep("02134", 3)
  dir_of <- function(z) data.frame(npi = c("1", "2", "3"), year = 2026,
                                   practice_zip5 = z, mailing_zip5 = z)
  ref <- data.frame(npi = c("1", "2", "3"), year = 2026, reference_zip5 = clean)

  expect_identical(attribute_geographic_concordance(dir_of(messy), ref),
                   attribute_geographic_concordance(dir_of(clean), ref))
  expect_identical(
    attribute_spatial_distance(dir_of(messy)[, 1:3], ref)$records$distance_km,
    attribute_spatial_distance(dir_of(clean)[, 1:3], ref)$records$distance_km
  )

  s1 <- data.frame(npi = "1", year = 2026, state = "MA", zip5 = "2134-5678")
  s2 <- data.frame(npi = "1", year = 2026, state = "MA", zip5 = 2134)
  hf <- attribute_hierarchical_truth_fusion(list(a = s1, b = s2))
  expect_identical(hf$entities$finest_resolved_grain, "zip5")
  expect_identical(hf$entities$finest_resolved_value, "02134")
})

# ---- logical flags ----------------------------------------------------------

test_that("coerce_logical_flag reads the missing codes mysterycall reads as NA", {
  expect_identical(coerce_logical_flag(c("N/A", "na", "unknown", "Missing", ".", " ", "")),
                   rep(NA, 7))
  expect_identical(coerce_logical_flag(c("Yes", "n", "TRUE", "0", "N/A")),
                   c(TRUE, FALSE, TRUE, FALSE, NA))
  # a real codebook drift still stops the call
  expect_error(coerce_logical_flag(c("yes", "maybe")), "unrecognised")
})
