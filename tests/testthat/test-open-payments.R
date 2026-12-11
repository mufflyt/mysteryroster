# Synthetic Open Payments rows only; profile IDs and NPIs are made up.
pay <- data.frame(
  Record_ID = c("r1", "r1", "r2", "r3", "r3"),
  Program_Year = c(2021, 2022, 2022, 2023, 2023),
  Payment_Publication_Date = c("2022-06-30", "2023-06-30", "2023-06-30", "2024-01-15", "2024-06-30"),
  Physician_Profile_ID = c("P1", "P1", "P1", "P2", "P2"),
  Total_Amount_of_Payment_USDollars = c("10", "12.50", "100", "40", "50"),
  stringsAsFactors = FALSE
)
map <- data.frame(Physician_Profile_ID = c("P1", "P2"), npi = c("1000000001", "1000000002"))

test_that("dedupe keeps the latest year, then latest publication, and reports counts", {
  out <- op_clean_general_payments(pay)
  expect_equal(nrow(out), 3)
  expect_equal(out$Total_Amount_of_Payment_USDollars[out$Record_ID == "r1"], 12.5)
  expect_equal(out$Total_Amount_of_Payment_USDollars[out$Record_ID == "r3"], 50)
  expect_equal(attr(out, "dedupe"),
               list(n_input = 5L, n_output = 3L, n_rows_dropped = 2L, n_records_republished = 2L))
  # row order of the input does not change which copy wins
  out2 <- op_clean_general_payments(pay[5:1, ])
  expect_equal(sort(out2$Total_Amount_of_Payment_USDollars), sort(out$Total_Amount_of_Payment_USDollars))
})

test_that("sums match a hand calculation (12.50 + 100 + 50 = 162.50)", {
  out <- op_clean_general_payments(pay, profile_npi = map)
  expect_equal(sum(out$Total_Amount_of_Payment_USDollars), 162.5)
  expect_equal(tapply(out$Total_Amount_of_Payment_USDollars, out$npi, sum)[["1000000001"]], 112.5)
})

test_that("a profile mapped to two NPIs errors instead of duplicating payments", {
  bad <- rbind(map, data.frame(Physician_Profile_ID = "P1", npi = "1000000009"))
  # the original bug: a join on this table turns 3 payments into 5 rows
  joined <- merge(op_clean_general_payments(pay), bad, by = "Physician_Profile_ID")
  expect_gt(nrow(joined), 3)
  expect_error(op_clean_general_payments(pay, profile_npi = bad), "P1.*duplicate payment rows")
})

test_that("a repeated identical mapping row is not a conflict and adds no rows", {
  out <- op_clean_general_payments(pay, profile_npi = rbind(map, map))
  expect_equal(nrow(out), 3)
  expect_equal(sum(out$Total_Amount_of_Payment_USDollars), 162.5)
})

test_that("unmatched profiles get NA npi, rows kept", {
  out <- op_clean_general_payments(pay, profile_npi = map[1, ])
  expect_equal(nrow(out), 3)
  expect_true(is.na(out$npi[out$Record_ID == "r3"]))
})

test_that("non-numeric, missing and negative amounts are refused, not silently NA", {
  p <- pay; p$Total_Amount_of_Payment_USDollars[3] <- "$1,000"
  expect_error(op_clean_general_payments(p), "non-numeric.*r2")
  p$Total_Amount_of_Payment_USDollars[3] <- NA
  expect_error(op_clean_general_payments(p), "r2")
  p$Total_Amount_of_Payment_USDollars[3] <- "-5"
  expect_error(op_clean_general_payments(p), "negative.*r2")
  # a bad value only on the superseded copy is dropped by dedupe, not an error
  p <- pay; p$Total_Amount_of_Payment_USDollars[1] <- "oops"
  expect_equal(nrow(op_clean_general_payments(p)), 3)
})

test_that("CPI adjustment matches hand calculation and states the base year", {
  cpi <- data.frame(year = c(2022, 2023, 2024), cpi = c(100, 120, 150), series_id = "CUUR0000SA0", period = "annual")
  out <- op_clean_general_payments(pay, cpi = cpi, base_year = 2024)
  expect_equal(attr(out, "cpi_base_year"), 2024)
  # 12.5*1.5 + 100*1.5 + 50*1.25 = 18.75 + 150 + 62.5
  expect_equal(sum(out$amount_adjusted), 231.25)
  expect_equal(out$amount_adjusted[out$Record_ID == "r3"], 62.5)
})

test_that("CPI table must be one series, one period basis, one row per year, covering every year", {
  cpi <- data.frame(year = c(2022, 2023, 2024), cpi = c(100, 120, 150))
  expect_error(op_clean_general_payments(pay, cpi = transform(cpi, series_id = c("A", "A", "B")), base_year = 2024), "one series_id")
  expect_error(op_clean_general_payments(pay, cpi = transform(cpi, period = c("M01", "annual", "annual")), base_year = 2024), "one period")
  expect_error(op_clean_general_payments(pay, cpi = rbind(cpi, cpi[1, ]), base_year = 2024), "one row per")
  expect_error(op_clean_general_payments(pay, cpi = cpi[-2, ], base_year = 2024), "2023")
  expect_error(op_clean_general_payments(pay, cpi = cpi, base_year = 2030), "2030")
  expect_error(op_clean_general_payments(pay, cpi = cpi), "together")
  expect_error(op_clean_general_payments(pay, base_year = 2024), "together")
})

test_that("missing required columns error", {
  expect_error(op_clean_general_payments(pay[, -1]), "Record_ID")
  expect_error(op_clean_general_payments(pay, profile_npi = data.frame(Physician_Profile_ID = "P1")), "npi")
})

test_that("Program_Year outranks publication date when a record is republished", {
  p <- data.frame(
    Record_ID = c("r9", "r9"), Program_Year = c(2023, 2022),
    Payment_Publication_Date = c("2024-01-01", "2024-06-30"),
    Physician_Profile_ID = "P1", Total_Amount_of_Payment_USDollars = c("7", "3")
  )
  expect_equal(op_clean_general_payments(p)$Total_Amount_of_Payment_USDollars, 7)
})

test_that("attaching NPIs leaves rows, order and columns otherwise unchanged", {
  p <- pay[c(3, 5), ]
  p$Physician_Profile_ID <- c("P2", "P1")
  base <- op_clean_general_payments(p)
  with_npi <- op_clean_general_payments(p, profile_npi = map)
  expect_identical(with_npi[names(base)], base)
  expect_equal(with_npi$npi, map$npi[match(base$Physician_Profile_ID, map$Physician_Profile_ID)])
})
