#' Standardize an ADSL-like data frame for Hy's Law review
#'
#' Harmonizes common CDISC Pilot / `pharmaverseadam` / `random.cdisc.data`
#' column variants so [prep_hyslaw_data()] can join treatment and population
#' flags.
#'
#' @param adsl A data frame with at least `USUBJID`.
#' @return A standardized ADSL data frame.
#' @export
standardize_adsl <- function(adsl) {
  checkmate::assert_data_frame(adsl)
  assert_required_cols(adsl, "USUBJID")

  trt_col <- first_present(adsl, c("TRT01A", "ARM"))
  out <- adsl
  out$STUDYID <- as.character(hy_col_or(adsl, "STUDYID", "MOCK-STUDY"))
  out$USUBJID <- as.character(adsl$USUBJID)
  out$TRT01A <- as.character(if (is.null(trt_col)) rep("Treatment A", nrow(adsl)) else adsl[[trt_col]])
  out$SAFFL <- as.character(hy_col_or(adsl, "SAFFL", "Y"))
  out$ITTFL <- as.character(hy_col_or(adsl, "ITTFL", out$SAFFL))
  for (col in c("SEX", "RACE", "COUNTRY")) {
    out[[col]] <- as.character(hy_col_or(adsl, col, NA_character_))
  }
  out[!duplicated(out$USUBJID), , drop = FALSE]
}


#' @keywords internal
require_first_col <- function(df, candidates, required_name) {
  col <- first_present(df, candidates)
  if (is.null(col)) {
    stop(sprintf("[ADLB] Missing required column(s): %s", required_name), call. = FALSE)
  }
  col
}


#' Standardize an ADLB / ADLBC-like data frame
#'
#' Maps Pilot `A1HI` to `ANRHI`, `ALKPH` to `ALP`, and common value columns
#' (`AVAL`, `LBSTRESN`) so [prep_hyslaw_data()] can compute ULN multiples.
#'
#' @param adlb A laboratory BDS data frame.
#' @param adsl Optional standardized ADSL used to back-fill `TRT01A`.
#' @return A standardized ADLB data frame.
#' @export
standardize_adlb <- function(adlb, adsl = NULL) {
  checkmate::assert_data_frame(adlb)
  checkmate::assert_data_frame(adsl, null.ok = TRUE)
  assert_required_cols(adlb, "USUBJID")

  aval_var <- require_first_col(adlb, c("AVAL", "LBSTRESN"), "AVAL")
  anrhi_var <- require_first_col(adlb, c("ANRHI", "A1HI", "LBSTNRHI"), "ANRHI")
  paramcd_var <- require_first_col(adlb, c("PARAMCD", "LBTESTCD"), "PARAMCD")

  paramcd <- toupper(trimws(as.character(adlb[[paramcd_var]])))
  paramcd[paramcd == "ALKPH"] <- "ALP"
  paramcd[paramcd == "TBILI"] <- "BILI"

  out <- adlb
  out$STUDYID <- as.character(hy_col_or(adlb, "STUDYID", "MOCK-STUDY"))
  out$USUBJID <- as.character(adlb$USUBJID)
  out$PARAMCD <- paramcd
  out$PARAM <- as.character(hy_col_or(adlb, "PARAM", hy_col_or(adlb, "LBTEST", paramcd)))
  out$AVAL <- as.numeric(adlb[[aval_var]])
  out$ANRHI <- as.numeric(adlb[[anrhi_var]])

  adt_col <- first_present(adlb, c("ADT", "LBDTC"))
  ady_col <- first_present(adlb, c("ADY", "LBDY"))
  visit_col <- first_present(adlb, c("AVISIT", "VISIT"))
  out$ADT <- if (is.null(adt_col)) as.Date(rep(NA, nrow(adlb))) else hy_to_date(adlb[[adt_col]])
  out$ADY <- if (is.null(ady_col)) rep(NA_real_, nrow(adlb)) else as.numeric(adlb[[ady_col]])
  if (!is.null(visit_col)) out$AVISIT <- as.character(adlb[[visit_col]])
  if ("BASE" %in% names(adlb)) out$BASE <- as.numeric(adlb$BASE)
  for (col in intersect(c("ONTRTFL", "ABLFL", "TRT01A"), names(adlb))) {
    out[[col]] <- as.character(adlb[[col]])
  }

  if (!is.null(adsl) && "TRT01A" %in% names(adsl)) {
    arm_map <- unique(adsl[, c("USUBJID", "TRT01A"), drop = FALSE])
    names(arm_map)[2L] <- "TRT01A_ADSL"
    out <- merge(out, arm_map, by = "USUBJID", all.x = TRUE, sort = FALSE)
    out$TRT01A <- if ("TRT01A" %in% names(out)) {
      ifelse(is_present_chr(out$TRT01A), out$TRT01A, out$TRT01A_ADSL)
    } else {
      out$TRT01A_ADSL
    }
    out$TRT01A_ADSL <- NULL
  }

  out
}
