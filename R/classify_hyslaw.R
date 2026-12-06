#' Classify eDISH peak quadrants and concurrent Hy's Law
#'
#' Peak eDISH uses each subject's **on-treatment** maximum ALT or AST / ULN
#' versus maximum bilirubin / ULN (not necessarily the same day). Concurrent
#' (biochemical potential) Hy's Law requires bilirubin meeting `bili_cut` on
#' or after an ALT/AST meeting `alt_cut`, within `window_days`. ALP meeting
#' `alp_cut` in the same window can optionally exclude the subject from
#' potential Hy's Law.
#'
#' Baseline records are kept for mDISH (peak / baseline) ratios. They are not
#' used as eDISH maxima.
#'
#' @param adsl ADSL-like data. Ignored when `prepped` is supplied.
#' @param adlb ADLB-like data. Ignored when `prepped` is supplied.
#' @param prepped Optional list from [prep_hyslaw_data()].
#' @param window_days Concurrent window in days after the ALT/AST elevation.
#'   Default `14` matches the pharmaverse admiral Hy's Law vignette.
#' @param alt_cut ALT/AST ULN multiple.
#' @param bili_cut Bilirubin ULN multiple.
#' @param alp_cut ALP ULN multiple used for cholestasis exclusion and the
#'   cholestatic screening plot.
#' @param exclude_alp If `TRUE`, concurrent cases with ALP meeting `alp_cut`
#'   in the window are not counted as potential Hy's Law.
#' @param compare `">="` (default) or `">"`. FDA / many CSR shells use
#'   strict greater-than; this package defaults to greater-or-equal.
#' @param ... Passed to [prep_hyslaw_data()] when `prepped` is `NULL`.
#'
#' @return The `prepped` list with a subject-level `subjects` data frame.
#' @export
classify_hyslaw <- function(adsl = NULL,
                            adlb = NULL,
                            prepped = NULL,
                            window_days = 14,
                            alt_cut = 3,
                            bili_cut = 2,
                            alp_cut = 2,
                            exclude_alp = TRUE,
                            compare = c(">=", ">"),
                            ...) {
  checkmate::assert_list(prepped, null.ok = TRUE)
  for (nm in c("window_days", "alt_cut", "bili_cut", "alp_cut")) {
    checkmate::assert_number(get(nm), lower = 0, finite = TRUE, .var.name = nm)
  }
  checkmate::assert_flag(exclude_alp)
  compare <- match.arg(compare)

  if (is.null(prepped)) {
    checkmate::assert_data_frame(adsl)
    checkmate::assert_data_frame(adlb)
    prepped <- prep_hyslaw_data(adsl = adsl, adlb = adlb, ...)
  }

  prepped[c("window_days", "alt_cut", "bili_cut", "alp_cut", "exclude_alp", "compare")] <- list(
    window_days, alt_cut, bili_cut, alp_cut, exclude_alp, compare
  )
  if (isTRUE(prepped$empty) || NROW(prepped$labs) == 0L) {
    prepped$subjects <- empty_subject_frame(prepped)
    return(prepped)
  }

  labs <- prepped$labs
  subject_var <- prepped$subject_var
  arm_var <- prepped$arm_var
  paramcd_var <- prepped$paramcd_var
  adt_var <- prepped$adt_var
  ady_var <- prepped$ady_var

  post <- labs[lab_is_post(labs), , drop = FALSE]
  base <- labs[lab_is_baseline(labs), , drop = FALSE]
  if (nrow(post) == 0L) post <- labs

  wide <- summarise_param_peaks(post, subject_var, paramcd_var, adt_var, ady_var) |>
    tidyr_safe_pivot(subject_var, paramcd_var)
  wide$peak_alt_uln <- wide$ALT
  wide$peak_ast_uln <- wide$AST
  wide$peak_bili_uln <- wide$BILI
  wide$peak_alp_uln <- wide$ALP
  wide$peak_altast_uln <- safe_pmax(wide$peak_alt_uln, wide$peak_ast_uln)

  if (nrow(base) > 0L) {
    bl <- summarise_param_peaks(base, subject_var, paramcd_var, adt_var, ady_var) |>
      tidyr_safe_pivot(subject_var, paramcd_var)
    bl <- bl[, c(subject_var, "ALT", "AST", "BILI", "ALP"), drop = FALSE]
    names(bl) <- c(subject_var, "base_alt_uln", "base_ast_uln", "base_bili_uln", "base_alp_uln")
    wide <- merge(wide, bl, by = subject_var, all.x = TRUE, sort = FALSE)
  } else {
    wide[c("base_alt_uln", "base_ast_uln", "base_bili_uln", "base_alp_uln")] <- NA_real_
  }
  wide$base_altast_uln <- safe_pmax(wide$base_alt_uln, wide$base_ast_uln)
  wide$peak_altast_bl <- safe_ratio(wide$peak_altast_uln, wide$base_altast_uln)
  wide$peak_bili_bl <- safe_ratio(wide$peak_bili_uln, wide$base_bili_uln)
  wide$peak_alp_bl <- safe_ratio(wide$peak_alp_uln, wide$base_alp_uln)

  conc <- concurrent_pairs(
    post, subject_var, paramcd_var, adt_var, window_days, alt_cut, bili_cut, alp_cut, compare, c("ALT", "AST")
  )
  conc_chol <- concurrent_pairs(
    post, subject_var, paramcd_var, adt_var, window_days, alp_cut, bili_cut, alp_cut, compare, "ALP", check_alp = FALSE
  )
  conc_chol <- conc_chol[, c(subject_var, "concurrent_hyslaw", "concurrent_altast_adt"), drop = FALSE]
  names(conc_chol) <- c(subject_var, "concurrent_cholestatic", "concurrent_alp_adt")

  arm_map <- unique(prepped$adsl[, c(subject_var, arm_var), drop = FALSE])
  arms <- unique(as.character(arm_map[[arm_var]][is_present_chr(arm_map[[arm_var]])]))
  subjects <- Reduce(
    function(x, y) merge(x, y, by = subject_var, all.x = TRUE, sort = FALSE),
    list(arm_map, wide, conc, conc_chol)
  )

  subjects$edish_quadrant <- quadrant_code(
    subjects$peak_altast_uln, subjects$peak_bili_uln, alt_cut, bili_cut, compare,
    c("hyslaw", "temple", "isolated_bili", "normal")
  )
  subjects$edish_quadrant_label <- unname(default_edish_quadrants()[subjects$edish_quadrant])
  subjects$cdish_quadrant <- quadrant_code(
    subjects$peak_alp_uln, subjects$peak_bili_uln, alp_cut, bili_cut, compare,
    c("both", "isolated_alp", "isolated_bili", "normal")
  )
  subjects$cdish_quadrant_label <- unname(default_cdish_quadrants()[subjects$cdish_quadrant])
  for (col in c("concurrent_hyslaw", "alp_elevated_in_window", "concurrent_cholestatic")) {
    subjects[[col]] <- isTRUE_na_false(subjects[[col]])
  }
  subjects$alp_missing <- is.na(subjects$peak_alp_uln)
  subjects$potential_hyslaw <- subjects$concurrent_hyslaw & (!isTRUE(exclude_alp) | !subjects$alp_elevated_in_window)
  subjects$r_ratio <- safe_ratio(subjects$peak_alt_uln, subjects$peak_alp_uln)
  subjects$r_ratio <- refine_r_ratio(subjects, post, subject_var, paramcd_var, adt_var)
  subjects$injury_pattern <- r_ratio_pattern(subjects$r_ratio)
  subjects[[arm_var]] <- factor_arm(subjects[[arm_var]], arms)

  prepped$subjects <- subjects
  prepped$empty <- FALSE
  prepped
}


#' @keywords internal
summarise_param_peaks <- function(labs, subject_var, paramcd_var, adt_var, ady_var) {
  if (nrow(labs) == 0L) {
    out <- data.frame(peak_ratio = numeric(), peak_adt = as.Date(character()), peak_ady = numeric())
    out[[subject_var]] <- character()
    out[[paramcd_var]] <- character()
    return(out)
  }
  peak_at <- function(ratio, vals, empty) {
    i <- which.max(ratio)
    if (length(i)) vals[[i]] else empty
  }
  peaks <- labs |>
    dplyr::group_by(.data[[subject_var]], .data[[paramcd_var]]) |>
    dplyr::summarise(
      peak_ratio = suppressWarnings(max(.data$RATIO_ULN, na.rm = TRUE)),
      peak_adt = peak_at(.data$RATIO_ULN, .data[[adt_var]], as.Date(NA)),
      peak_ady = as.numeric(peak_at(.data$RATIO_ULN, .data[[ady_var]], NA_real_)),
      .groups = "drop"
    )
  peaks$peak_ratio[!is.finite(peaks$peak_ratio)] <- NA_real_
  peaks
}


#' @keywords internal
tidyr_safe_pivot <- function(peaks, subject_var, paramcd_var) {
  peaks <- as.data.frame(peaks, stringsAsFactors = FALSE)
  params <- unique(as.character(peaks[[paramcd_var]]))
  params <- params[is_present_chr(params)]
  base <- unique(peaks[, subject_var, drop = FALSE])
  if (nrow(base) == 0L) {
    base <- stats::setNames(data.frame(character(), stringsAsFactors = FALSE), subject_var)
  }
  for (pc in params) {
    keep <- peaks[peaks[[paramcd_var]] == pc, c(subject_var, "peak_ratio", "peak_adt", "peak_ady"), drop = FALSE]
    names(keep) <- c(subject_var, pc, paste0(pc, "_ADT"), paste0(pc, "_ADY"))
    base <- merge(base, keep, by = subject_var, all.x = TRUE, sort = FALSE)
  }
  for (pc in setdiff(c("ALT", "AST", "BILI", "ALP"), names(base))) {
    base[[pc]] <- NA_real_
  }
  base
}


#' @keywords internal
empty_subject_frame <- function(prepped) {
  subject_var <- prepped$subject_var %||% "USUBJID"
  arm_var <- prepped$arm_var %||% "TRT01A"
  cols <- list(
    num = c(
      "peak_alt_uln", "peak_ast_uln", "peak_bili_uln", "peak_alp_uln", "peak_altast_uln",
      "base_alt_uln", "base_ast_uln", "base_bili_uln", "base_alp_uln", "base_altast_uln",
      "peak_altast_bl", "peak_bili_bl", "peak_alp_bl"
    ),
    chr = c("edish_quadrant", "edish_quadrant_label", "cdish_quadrant", "cdish_quadrant_label"),
    lgl = c("concurrent_hyslaw", "alp_elevated_in_window", "concurrent_cholestatic", "alp_missing", "potential_hyslaw"),
    r_num = "r_ratio",
    r_chr = "injury_pattern",
    dt = c("concurrent_altast_adt", "concurrent_bili_adt", "concurrent_alp_adt"),
    id = c(subject_var, arm_var)
  )
  proto <- list(
    num = numeric(), chr = character(), lgl = logical(),
    r_num = numeric(), r_chr = character(), dt = as.Date(character()), id = character()
  )
  out <- unlist(Map(function(nms, p) stats::setNames(rep(list(p), length(nms)), nms), cols, proto), recursive = FALSE)
  names(out) <- unlist(cols, use.names = FALSE)
  as.data.frame(out, stringsAsFactors = FALSE)
}


#' @keywords internal
refine_r_ratio <- function(subjects, labs, subject_var, paramcd_var, adt_var) {
  r <- subjects$r_ratio
  if (nrow(subjects) == 0L || nrow(labs) == 0L || !"concurrent_altast_adt" %in% names(subjects)) {
    return(r)
  }
  has_dt <- !is.na(subjects$concurrent_altast_adt)
  if (!any(has_dt)) return(r)
  first_ratio <- function(param) {
    sub <- labs[labs[[paramcd_var]] == param & !is.na(labs[[adt_var]]), , drop = FALSE]
    keys <- paste(sub[[subject_var]], sub[[adt_var]], sep = "\r")
    keep <- !duplicated(keys)
    stats::setNames(sub$RATIO_ULN[keep], keys[keep])
  }
  q_keys <- paste(subjects[[subject_var]][has_dt], subjects$concurrent_altast_adt[has_dt], sep = "\r")
  alt <- unname(first_ratio("ALT")[q_keys])
  alp <- unname(first_ratio("ALP")[q_keys])
  ok <- !is.na(alt) & !is.na(alp) & alp > 0
  r[which(has_dt)[ok]] <- alt[ok] / alp[ok]
  r
}


#' @keywords internal
concurrent_pairs <- function(labs,
                             subject_var,
                             paramcd_var,
                             adt_var,
                             window_days,
                             alt_cut,
                             bili_cut,
                             alp_cut,
                             compare = ">=",
                             at_params = c("ALT", "AST"),
                             check_alp = TRUE) {
  elev_dates <- function(params, cut) {
    keep <- labs[[paramcd_var]] %in% params & meets_cut(labs$RATIO_ULN, cut, compare) & !is.na(labs[[adt_var]])
    sub <- labs[keep, c(subject_var, adt_var), drop = FALSE]
    if (nrow(sub) == 0L) list() else split(sub[[adt_var]], as.character(sub[[subject_var]]))
  }
  altast <- elev_dates(at_params, alt_cut)
  bili <- elev_dates("BILI", bili_cut)
  alp <- if (isTRUE(check_alp)) elev_dates("ALP", alp_cut) else list()

  ids <- unique(as.character(labs[[subject_var]]))
  out <- data.frame(
    concurrent_hyslaw = FALSE,
    alp_elevated_in_window = FALSE,
    concurrent_altast_adt = as.Date(rep(NA, length(ids))),
    concurrent_bili_adt = as.Date(rep(NA, length(ids))),
    stringsAsFactors = FALSE
  )
  out[[subject_var]] <- ids

  candidates <- intersect(names(altast), names(bili))
  for (id in candidates) {
    aa <- altast[[id]]
    bb <- bili[[id]]
    for (j in seq_along(aa)) {
      delta <- as.numeric(bb - aa[[j]])
      ok <- which(!is.na(delta) & delta >= 0 & delta <= window_days)
      if (length(ok) == 0L) next
      i <- match(id, ids)
      out$concurrent_hyslaw[[i]] <- TRUE
      out$concurrent_altast_adt[[i]] <- aa[[j]]
      out$concurrent_bili_adt[[i]] <- bb[[ok[[1L]]]]
      if (isTRUE(check_alp) && !is.null(alp[[id]])) {
        alp_delta <- as.numeric(alp[[id]] - aa[[j]])
        out$alp_elevated_in_window[[i]] <- any(!is.na(alp_delta) & alp_delta >= 0 & alp_delta <= window_days)
      }
      break
    }
  }
  out
}
