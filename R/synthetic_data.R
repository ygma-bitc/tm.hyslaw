#' Build synthetic ADSL / ADLB fixtures for Hy's Law demos and tests
#'
#' Seeds subjects into the four eDISH peak quadrants and two extra patterns
#' that distinguish peak-only Hy's Law from concurrent-window monitoring:
#' a peak pair outside the bilirubin window, and a concurrent pair with
#' elevated ALP (cholestasis exclusion).
#'
#' @param n_extra `integer(1)` Extra normal-range subjects per arm.
#' @param seed `integer(1)` Random seed for extra subjects only.
#'
#' @return A list with `ADSL` and `ADLB`.
#'
#' @examples
#' data <- make_synthetic_hyslaw_data(seed = 1L)
#' names(data)
#' unique(data$ADLB$PARAMCD)
#'
#' @export
make_synthetic_hyslaw_data <- function(n_extra = 6L, seed = 20260829L) {
  checkmate::assert_integerish(n_extra, len = 1L, lower = 0L)
  checkmate::assert_integerish(seed, len = 1L)

  origin <- as.Date("2024-01-01")
  params <- c("ALT", "AST", "BILI", "ALP")
  uln <- c(ALT = 40, AST = 40, BILI = 17, ALP = 120)
  param_names <- c(
    ALT = "Alanine Aminotransferase (U/L)",
    AST = "Aspartate Aminotransferase (U/L)",
    BILI = "Bilirubin (umol/L)",
    ALP = "Alkaline Phosphatase (U/L)"
  )

  panel <- function(usubjid, ady, mults, ontrt = "Y") {
    ady_i <- as.integer(ady)
    data.frame(
      STUDYID = "HYLAW-SYN",
      USUBJID = usubjid,
      PARAMCD = params,
      PARAM = unname(param_names[params]),
      AVAL = unname(uln[params] * mults),
      ANRHI = unname(uln[params]),
      ADY = ady_i,
      ADT = origin + ady_i,
      AVISIT = paste("Day", ady_i),
      ONTRTFL = ontrt,
      ABLFL = ifelse(ady_i <= 0L, "Y", ""),
      stringsAsFactors = FALSE
    )
  }

  patterns <- list(
    concurrent = list(list(0L, c(0.8, 0.7, 0.6, 0.9), "N"), list(10L, c(4.2, 3.6, 1.1, 1.1), "Y"),
                      list(16L, c(2.0, 1.8, 2.4, 1.2), "Y")),
    peak_only = list(list(0L, c(0.9, 0.8, 0.7, 0.8), "N"), list(8L, c(4.5, 3.8, 1.0, 1.0), "Y"),
                     list(40L, c(1.4, 1.2, 2.6, 1.1), "Y")),
    alp_exclude = list(list(0L, c(0.8, 0.8, 0.6, 0.9), "N"), list(12L, c(3.8, 3.2, 1.0, 2.6), "Y"),
                       list(18L, c(2.2, 1.9, 2.3, 2.4), "Y")),
    temple = list(list(0L, c(0.7, 0.7, 0.5, 0.8), "N"), list(14L, c(5.0, 4.2, 1.2, 1.1), "Y")),
    isolated_bili = list(list(0L, c(0.8, 0.7, 0.6, 0.9), "N"), list(20L, c(1.6, 1.4, 2.5, 1.0), "Y")),
    normal = list(list(0L, c(0.7, 0.6, 0.5, 0.8), "N"), list(21L, c(1.2, 1.1, 0.8, 0.9), "Y"))
  )

  fixed_ids <- c(
    "P-HY-01", "P-TEMP-01", "P-BILI-01", "P-NORM-01",
    "I-HY-01", "I-PEAK-01", "I-ALP-01", "I-TEMP-01", "I-BILI-01", "I-NORM-01"
  )
  fixed_arms <- c(rep("Placebo", 4L), rep("Investigational", 6L))
  fixed_pats <- c(
    "concurrent", "temple", "isolated_bili", "normal",
    "concurrent", "peak_only", "alp_exclude", "temple", "isolated_bili", "normal"
  )

  adlb_fixed <- do.call(rbind, Map(function(id, pat) {
    do.call(rbind, lapply(patterns[[pat]], function(v) panel(id, v[[1L]], v[[2L]], v[[3L]])))
  }, fixed_ids, fixed_pats))

  make_adsl <- function(ids, arms, sex, race, country) {
    data.frame(
      STUDYID = "HYLAW-SYN", USUBJID = ids, TRT01A = arms, SAFFL = "Y", ITTFL = "Y",
      SEX = sex, RACE = race, COUNTRY = country, stringsAsFactors = FALSE
    )
  }

  fixed_adsl <- make_adsl(
    fixed_ids, fixed_arms,
    rep(c("F", "M"), 5L),
    c("WHITE", "ASIAN", "WHITE", "BLACK", "WHITE", "ASIAN", "WHITE", "BLACK", "WHITE", "ASIAN"),
    rep_len(c("USA", "CAN", "GBR"), length(fixed_ids))
  )

  extra <- NULL
  extra_adsl <- NULL
  if (n_extra > 0L) {
    set.seed(as.integer(seed))
    extra_ids <- c(sprintf("P-X-%02d", seq_len(n_extra)), sprintf("I-X-%02d", seq_len(n_extra)))
    idx <- seq_along(extra_ids)
    extra <- do.call(rbind, lapply(extra_ids, function(id) {
      rbind(
        panel(id, 0L, c(0.6 + stats::runif(1L, 0, 0.3), 0.6, 0.5, 0.8), "N"),
        panel(id, 21L, c(0.8 + stats::runif(1L, 0, 0.5), 0.9, 0.7, 0.9), "Y")
      )
    }))
    extra_adsl <- make_adsl(
      extra_ids,
      c(rep("Placebo", n_extra), rep("Investigational", n_extra)),
      ifelse(idx %% 2L == 0L, "F", "M"),
      ifelse(idx %% 3L == 0L, "ASIAN", "WHITE"),
      c("USA", "CAN", "GBR")[((idx - 1L) %% 3L) + 1L]
    )
  }

  adsl <- rbind(fixed_adsl, extra_adsl)
  adsl$TRT01A <- factor(adsl$TRT01A, levels = c("Placebo", "Investigational"))
  adlb <- rbind(adlb_fixed, extra)
  rownames(adsl) <- NULL
  rownames(adlb) <- NULL
  list(ADSL = adsl, ADLB = adlb)
}
