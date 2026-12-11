#' Clean CMS Open Payments general payments
#'
#' Deduplicates republished records, attaches at most one NPI per
#' `Physician_Profile_ID`, coerces amounts to numbers, and optionally adds an
#' inflation-adjusted amount.
#'
#' @details
#' CMS republishes a payment under the same `Record_ID` when it is corrected.
#' Only the latest copy is kept: highest `Program_Year`, then latest
#' `Payment_Publication_Date` when that column is present. Counts are in the
#' `"dedupe"` attribute.
#'
#' The NPI is attached with [match()], never a join, so a payment row can
#' never be duplicated. A `Physician_Profile_ID` that maps to more than one
#' distinct NPI is an error: picking one would be a guess, and joining on it
#' would multiply payments (the self-join bug this function replaces).
#'
#' Amounts that are missing, non-numeric (including `"$1,000"`) or negative
#' are an error listing the offending `Record_ID`s, never coerced to `NA`.
#'
#' @param payments Data frame with `Record_ID`, `Program_Year`,
#'   `Physician_Profile_ID` and `Total_Amount_of_Payment_USDollars`; optional
#'   `Payment_Publication_Date`.
#' @param profile_npi Optional data frame with `Physician_Profile_ID` and
#'   `npi`. When given, an `npi` column is added (`NA` when unmatched).
#' @param cpi Optional data frame with `year` and `cpi`, plus optional
#'   `series_id` and `period` columns, each of which must hold a single value.
#'   One row per year. Must cover `base_year` and every `Program_Year`.
#' @param base_year Year whose dollars `amount_adjusted` is expressed in.
#'   Required with `cpi`, and only with `cpi`.
#' @return A tibble, one row per `Record_ID`, with
#'   `Total_Amount_of_Payment_USDollars` numeric, `npi` when `profile_npi` is
#'   given, and `amount_adjusted` when `cpi` is given. Attributes: `"dedupe"`
#'   (`n_input`, `n_output`, `n_rows_dropped`, `n_records_republished`) and,
#'   with `cpi`, `"cpi_base_year"`.
#' @examples
#' p <- data.frame(
#'   Record_ID = c("r1", "r1", "r2"), Program_Year = c(2021, 2022, 2022),
#'   Physician_Profile_ID = c("A", "A", "B"),
#'   Total_Amount_of_Payment_USDollars = c("10", "12.5", "100")
#' )
#' cpi <- data.frame(year = c(2022, 2024), cpi = c(100, 110))
#' op_clean_general_payments(p, data.frame(Physician_Profile_ID = "A", npi = "1234567893"),
#'                           cpi = cpi, base_year = 2024)
#' @export
op_clean_general_payments <- function(payments, profile_npi = NULL, cpi = NULL, base_year = NULL) {
  fn <- "op_clean_general_payments"
  amt <- "Total_Amount_of_Payment_USDollars"
  checkmate::assert_data_frame(payments)
  need <- c("Record_ID", "Program_Year", "Physician_Profile_ID", amt)
  miss <- setdiff(need, names(payments))
  if (length(miss)) stop(sprintf("%s: payments is missing column(s): %s", fn, paste(miss, collapse = ", ")), call. = FALSE)
  if (is.null(cpi) != is.null(base_year)) {
    stop(sprintf("%s: supply cpi and base_year together, or neither.", fn), call. = FALSE)
  }
  ids <- function(x) paste(utils::head(unique(x), 5), collapse = ", ")

  p <- as.data.frame(payments, stringsAsFactors = FALSE)
  p$Record_ID <- trimws(as.character(p$Record_ID))
  if (anyNA(p$Record_ID) || any(!nzchar(p$Record_ID))) stop(sprintf("%s: Record_ID has missing values.", fn), call. = FALSE)
  yr <- suppressWarnings(as.numeric(as.character(p$Program_Year)))
  if (anyNA(yr)) stop(sprintf("%s: Program_Year is missing or non-numeric for Record_ID %s.", fn, ids(p$Record_ID[is.na(yr)])), call. = FALSE)
  p$Program_Year <- yr

  # Latest publication first, then keep the first row per Record_ID.
  pub <- if ("Payment_Publication_Date" %in% names(p)) as.Date(as.character(p$Payment_Publication_Date), tryFormats = c("%Y-%m-%d", "%m/%d/%Y"), optional = TRUE) else rep(as.Date(NA), nrow(p))
  ord <- order(p$Record_ID, -p$Program_Year, -as.numeric(pub), na.last = TRUE)
  p <- p[ord, , drop = FALSE]
  keep <- !duplicated(p$Record_ID)
  dedupe <- list(
    n_input = nrow(payments), n_output = sum(keep), n_rows_dropped = sum(!keep),
    n_records_republished = length(unique(p$Record_ID[!keep]))
  )
  p <- p[keep, , drop = FALSE]

  raw <- trimws(as.character(p[[amt]]))
  num <- suppressWarnings(as.numeric(raw))
  bad <- is.na(num)
  if (any(bad)) stop(sprintf("%s: %s is missing or non-numeric for %d record(s), e.g. Record_ID %s.", fn, amt, sum(bad), ids(p$Record_ID[bad])), call. = FALSE)
  if (any(num < 0)) stop(sprintf("%s: %s is negative for %d record(s), e.g. Record_ID %s.", fn, amt, sum(num < 0), ids(p$Record_ID[num < 0])), call. = FALSE)
  p[[amt]] <- num

  if (!is.null(profile_npi)) {
    checkmate::assert_data_frame(profile_npi)
    miss <- setdiff(c("Physician_Profile_ID", "npi"), names(profile_npi))
    if (length(miss)) stop(sprintf("%s: profile_npi is missing column(s): %s", fn, paste(miss, collapse = ", ")), call. = FALSE)
    if ("npi" %in% names(p)) stop(sprintf("%s: payments already has an 'npi' column.", fn), call. = FALSE)
    map <- unique(data.frame(
      pid = trimws(as.character(profile_npi$Physician_Profile_ID)),
      npi = trimws(as.character(profile_npi$npi)), stringsAsFactors = FALSE
    ))
    map <- map[!is.na(map$pid) & !is.na(map$npi) & nzchar(map$npi), , drop = FALSE]
    multi <- unique(map$pid[duplicated(map$pid)])
    if (length(multi)) {
      stop(sprintf(paste0("%s: %d Physician_Profile_ID(s) map to more than one NPI (e.g. %s). ",
                          "Joining would duplicate payment rows; resolve the profile_npi table to one NPI per profile."),
                   fn, length(multi), ids(multi)), call. = FALSE)
    }
    p$npi <- map$npi[match(trimws(as.character(p$Physician_Profile_ID)), map$pid)]
  }

  if (!is.null(cpi)) {
    checkmate::assert_data_frame(cpi, min.rows = 1)
    checkmate::assert_number(base_year)
    miss <- setdiff(c("year", "cpi"), names(cpi))
    if (length(miss)) stop(sprintf("%s: cpi is missing column(s): %s", fn, paste(miss, collapse = ", ")), call. = FALSE)
    for (col in intersect(c("series_id", "period"), names(cpi))) {
      if (length(unique(cpi[[col]])) != 1L) {
        stop(sprintf("%s: cpi must hold one %s, found %s.", fn, col, paste(unique(cpi[[col]]), collapse = ", ")), call. = FALSE)
      }
    }
    cy <- as.numeric(cpi$year); cv <- as.numeric(cpi$cpi)
    if (anyNA(cy) || anyDuplicated(cy)) stop(sprintf("%s: cpi must have one row per non-missing year.", fn), call. = FALSE)
    if (anyNA(cv) || any(cv <= 0)) stop(sprintf("%s: cpi values must be positive numbers.", fn), call. = FALSE)
    absent <- setdiff(c(base_year, p$Program_Year), cy)
    if (length(absent)) stop(sprintf("%s: cpi has no row for year(s) %s.", fn, paste(sort(absent), collapse = ", ")), call. = FALSE)
    p$amount_adjusted <- p[[amt]] * cv[cy == base_year] / cv[match(p$Program_Year, cy)]
  }

  out <- tibble::as_tibble(p)
  attr(out, "dedupe") <- dedupe
  if (!is.null(cpi)) attr(out, "cpi_base_year") <- base_year
  out
}
