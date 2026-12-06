#' @keywords internal
`%||%` <- function(x, y) {
  if (is.null(x)) y else x
}


#' @keywords internal
assert_required_cols <- function(df, cols, df_name = deparse(substitute(df))) {
  checkmate::assert_data_frame(df)
  checkmate::assert_character(cols, min.len = 1L, any.missing = FALSE)
  checkmate::assert_string(df_name)

  missing_cols <- setdiff(cols, names(df))
  if (length(missing_cols) > 0L) {
    stop(
      sprintf("[%s] Missing required column(s): %s", df_name, paste(missing_cols, collapse = ", ")),
      call. = FALSE
    )
  }
  invisible(TRUE)
}


#' @keywords internal
is_present_chr <- function(x) {
  !is.na(x) & nzchar(trimws(as.character(x)))
}


#' @keywords internal
eq_chr <- function(x, value) {
  toupper(trimws(as.character(x))) == toupper(trimws(as.character(value)))
}


#' @keywords internal
isTRUE_na_false <- function(x) {
  out <- as.logical(x)
  !is.na(out) & out
}


#' @keywords internal
safe_ratio <- function(num, denom) {
  ifelse(!is.na(denom) & denom > 0, num / denom, NA_real_)
}


#' @keywords internal
safe_pmax <- function(a, b) {
  out <- suppressWarnings(pmax(a, b, na.rm = TRUE))
  out[!is.finite(out)] <- NA_real_
  out
}


#' @keywords internal
hy_col_or <- function(df, col, default) {
  if (col %in% names(df)) {
    return(df[[col]])
  }
  if (length(default) == nrow(df)) default else rep(default, nrow(df))
}


#' @keywords internal
hy_to_date <- function(x, origin = "1960-01-01") {
  if (inherits(x, "Date")) return(x)
  if (inherits(x, "POSIXt")) return(as.Date(x))
  if (is.numeric(x)) return(as.Date(x, origin = origin))
  suppressWarnings(as.Date(substr(as.character(x), 1L, 10L)))
}


#' Default eDISH quadrant labels
#'
#' Corner / table labels follow the hepatocellular screening plot (peak
#' maxima). The upper-left quadrant is named Cholestasis, matching FDA ST&F
#' / CDISC ADDILI slide language.
#'
#' @return A named character vector of quadrant codes and display labels.
#' @export
default_edish_quadrants <- function() {
  c(
    hyslaw = "Hy's Law",
    temple = "Temple's corollary",
    isolated_bili = "Cholestasis",
    normal = "Normal or near normal"
  )
}


#' Default cholestatic screening (ALP vs bilirubin) quadrant labels
#'
#' @return A named character vector of quadrant codes and display labels.
#' @export
default_cdish_quadrants <- function() {
  c(
    both = "ALP and BILI elevated",
    isolated_alp = "Isolated ALP elevation",
    isolated_bili = "Isolated hyperbilirubinemia",
    normal = "Normal or near normal"
  )
}


#' @keywords internal
meets_cut <- function(x, cut, op = ">=") {
  !is.na(x) & (if (identical(op, ">")) x > cut else x >= cut)
}


#' @keywords internal
cut_op_label <- function(op = ">=") {
  if (identical(op, ">")) ">" else ">="
}


#' @keywords internal
lab_is_baseline <- function(labs) {
  if ("ABLFL" %in% names(labs)) return(eq_chr(labs$ABLFL, "Y"))
  if ("ADY" %in% names(labs)) {
    ady <- as.numeric(labs$ADY)
    return(!is.na(ady) & ady <= 0)
  }
  rep(FALSE, nrow(labs))
}


#' @keywords internal
lab_is_post <- function(labs) {
  if ("ONTRTFL" %in% names(labs)) return(eq_chr(labs$ONTRTFL, "Y"))
  if ("ADY" %in% names(labs)) {
    ady <- as.numeric(labs$ADY)
    return(!is.na(ady) & ady > 0)
  }
  !lab_is_baseline(labs)
}


#' @keywords internal
quadrant_code <- function(x, y, x_cut, y_cut, op = ">=", codes) {
  x_hi <- meets_cut(x, x_cut, op)
  y_hi <- meets_cut(y, y_cut, op)
  dplyr::case_when(
    x_hi & y_hi ~ codes[[1L]],
    x_hi & !y_hi ~ codes[[2L]],
    !x_hi & y_hi ~ codes[[3L]],
    TRUE ~ codes[[4L]]
  )
}


#' @keywords internal
r_ratio_pattern <- function(r_ratio) {
  dplyr::case_when(
    is.na(r_ratio) ~ NA_character_,
    r_ratio >= 5 ~ "Hepatocellular",
    r_ratio > 2 ~ "Mixed",
    TRUE ~ "Cholestatic"
  )
}


#' @keywords internal
factor_arm <- function(x, arms) {
  factor(as.character(x), levels = arms)
}


#' @keywords internal
format_count_pct <- function(n, n_col) {
  pct <- if (!is.na(n_col) && n_col > 0) 100 * n / n_col else NA_real_
  rtables::rcell(c(as.integer(n), pct), format = "xx (xx.x)")
}


#' @keywords internal
first_present <- function(df, candidates) {
  hit <- intersect(candidates, names(df))
  if (length(hit) == 0L) NULL else hit[[1L]]
}


#' Coerce treatment and population selectors to single-column ADSL picks.
#'
#' Character vectors are deprecated and become
#' `teal.picks::variables(choices, selected, multiple = FALSE)`.
#' Names on those vectors are dropped so [teal.picks::picks_ui()] can show
#' column labels from the data. `group_vars` replaces `arm_var` when both
#' are supplied. `population_choices` replaces `population_var`; a length-1
#' `population_var` string is then the selected flag.
#'
#' @param arm_var (`variables`, `picks`, or `character`) treatment column.
#' @param group_vars (`NULL` or `character`) deprecated treatment choices.
#' @param population_var (`variables`, `picks`, or `character`) population flag.
#' @param population_choices (`NULL` or `character`) deprecated flag choices.
#' @param adsl_name (`character(1)`) ADSL name in `teal_data`.
#' @param fn_name (`character(1)`) exported function name used in the warning.
#' @param user_env Calling environment for [lifecycle::deprecate_warn()].
#'
#' @return A list with `arm_var` and `population_var` [`teal.picks::picks()`] objects.
#' @keywords internal
#' @noRd
migrate_hyslaw_selectors <- function(arm_var,
                                     group_vars,
                                     population_var,
                                     population_choices,
                                     adsl_name,
                                     fn_name,
                                     user_env = rlang::caller_env()) {
  checkmate::assert_string(adsl_name)
  checkmate::assert_string(fn_name)

  bind_adsl <- function(vars) {
    teal.picks::picks(teal.picks::datasets(choices = adsl_name, selected = adsl_name), vars)
  }

  as_picks <- function(x, arg_name) {
    if (inherits(x, "picks")) {
      if (is.null(x$variables)) {
        stop(sprintf("`%s` must include `teal.picks::variables()`.", arg_name), call. = FALSE)
      }
      vars <- x$variables
    } else if (inherits(x, "variables")) {
      vars <- x
    } else {
      stop(
        sprintf("`%s` must be a `teal.picks::variables()` object or a character vector of column names.", arg_name),
        call. = FALSE
      )
    }
    if (isTRUE(attr(vars, "multiple", exact = TRUE))) {
      stop(sprintf("`%s` must set `multiple = FALSE`.", arg_name), call. = FALSE)
    }
    if (inherits(x, "picks") && !is.null(x$datasets)) x else bind_adsl(vars)
  }

  from_character <- function(x, arg_name, what, with = NULL, selected = NULL) {
    checkmate::assert_character(x, min.len = 1L, any.missing = FALSE, min.chars = 1L, .var.name = arg_name)
    lifecycle::deprecate_warn(
      when = "0.2.0",
      what = what,
      with = with,
      details = paste(
        "Pass `teal.picks::variables(choices, selected, multiple = FALSE)`.",
        "Names on the character vector are ignored.",
        "The selector shows column labels from the data."
      ),
      user_env = user_env
    )
    choices <- unique(unname(x))
    selected <- if (is.null(selected)) choices[[1L]] else unname(selected)[[1L]]
    if (!selected %in% choices) {
      choices <- c(selected, choices)
    }
    bind_adsl(teal.picks::variables(choices = choices, selected = selected, multiple = FALSE))
  }

  coerce_selector <- function(src, arg_name, with = NULL, selected = NULL) {
    if (!is.character(src)) return(as_picks(src, arg_name))
    from_character(
      src,
      arg_name = arg_name,
      what = sprintf("%s(%s =)", fn_name, arg_name),
      with = with,
      selected = selected
    )
  }

  arm_picks <- if (!is.null(group_vars)) {
    coerce_selector(group_vars, "group_vars", with = sprintf("%s(arm_var =)", fn_name))
  } else {
    coerce_selector(arm_var, "arm_var")
  }

  scalar_pop <- is.character(population_var) && length(population_var) == 1L
  pop_picks <- if (!is.null(population_choices)) {
    coerce_selector(
      population_choices,
      "population_choices",
      with = sprintf("%s(population_var =)", fn_name),
      selected = if (scalar_pop) unname(population_var) else NULL
    )
  } else if (scalar_pop) {
    sel <- unname(population_var)
    coerce_selector(unique(c(sel, "SAFFL", "ITTFL")), "population_var", selected = sel)
  } else {
    coerce_selector(population_var, "population_var")
  }

  list(arm_var = arm_picks, population_var = pop_picks)
}


#' First selected column name from a resolved `picks` object.
#'
#' @param resolved Resolved picks from [teal.picks::picks_srv()].
#' @return `character(1)` or `character(0)`.
#' @keywords internal
#' @noRd
selected_column_name <- function(resolved) {
  selected <- resolved$variables$selected
  if (length(selected) < 1L) character() else as.character(unname(selected[[1L]]))
}


#' Format a namespaced tm.hyslaw function call for "Show R Code".
#'
#' @keywords internal
#' @noRd
format_pkg_call <- function(fn, args, raw_args = character(), assign = NULL, prefix = "") {
  head <- if (is.null(assign)) {
    sprintf("%stm.hyslaw::%s(", prefix, fn)
  } else {
    sprintf("%s%s <- tm.hyslaw::%s(", prefix, assign, fn)
  }
  lines <- vapply(
    names(args),
    function(nm) {
      val <- if (nm %in% raw_args) args[[nm]] else paste(deparse(args[[nm]]), collapse = "")
      sprintf("%s  %s = %s", prefix, nm, val)
    },
    character(1L)
  )
  if (length(lines) > 1L) {
    lines[-length(lines)] <- paste0(lines[-length(lines)], ",")
  }
  paste(c(head, lines, paste0(prefix, ")")), collapse = "\n")
}
