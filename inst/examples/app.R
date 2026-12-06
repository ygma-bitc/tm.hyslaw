# Local teal demo for tm_g_edish() and tm_t_hyslaw()
#
# Data priority:
#   1. Existing ADSL / ADLB objects in the global environment
#   2. pharmaverseadam::adsl / adlb
#   3. Local CDISC Pilot XPTs in data-raw/ (adsl.xpt, adlbc.xpt)
#   4. Fully synthetic mock data via make_synthetic_hyslaw_data()
#
# CDISC Pilot source (attribute to CDISC; do not commit XPTs):
#   https://github.com/cdisc-org/sdtm-adam-pilot-project
#
# Exploratory review only; not a submission TFL.

suppressPackageStartupMessages({
  library(shiny)
  library(teal)
  library(teal.data)
  library(teal.picks)
  library(tm.hyslaw)
})

if (
  identical(getOption("teal.lockfile.mode", "auto"), "auto") &&
    (!requireNamespace("mirai", quietly = TRUE) || !requireNamespace("renv", quietly = TRUE))
) {
  options(teal.lockfile.mode = "disabled")
}

`%||%` <- function(x, y) if (is.null(x)) y else x

pick_object <- function(...) {
  for (nm in c(...)) {
    if (exists(nm, envir = .GlobalEnv, inherits = FALSE)) return(get(nm, envir = .GlobalEnv))
  }
  NULL
}

find_data_raw_file <- function(filename) {
  candidates <- file.path(c("data-raw", file.path("..", "data-raw"), file.path("..", "..", "data-raw")), filename)
  existing <- candidates[file.exists(candidates)]
  if (length(existing) == 0L) NULL else normalizePath(existing[[1L]], winslash = "/", mustWork = TRUE)
}

load_open_data <- function() {
  real_adsl <- pick_object("ADSL", "adsl")
  real_adlb <- pick_object("ADLB", "adlb", "ADLBC", "adlbc")
  if (!is.null(real_adsl) && !is.null(real_adlb)) {
    return(list(
      ADSL = standardize_adsl(real_adsl), ADLB = standardize_adlb(real_adlb, real_adsl), source = "global-env"
    ))
  }
  if (requireNamespace("pharmaverseadam", quietly = TRUE)) {
    adsl <- tryCatch(pharmaverseadam::adsl, error = function(e) NULL)
    adlb <- tryCatch(pharmaverseadam::adlb, error = function(e) NULL)
    if (!is.null(adsl) && !is.null(adlb)) {
      message("Loading pharmaverseadam::adsl / adlb (exploratory demo, not a submission TFL).")
      return(list(ADSL = standardize_adsl(adsl), ADLB = standardize_adlb(adlb, adsl), source = "pharmaverseadam"))
    }
  }
  if (requireNamespace("haven", quietly = TRUE)) {
    adsl_path <- find_data_raw_file("adsl.xpt")
    adlb_path <- find_data_raw_file("adlbc.xpt")
    if (!is.null(adsl_path) && !is.null(adlb_path)) {
      message(
        "Loading CDISC Pilot ADaM XPTs from data-raw/ ",
        "(source: cdisc-org/sdtm-adam-pilot-project; attribute to CDISC)."
      )
      adsl <- standardize_adsl(haven::read_xpt(adsl_path))
      return(list(ADSL = adsl, ADLB = standardize_adlb(haven::read_xpt(adlb_path), adsl), source = "cdisc-pilot"))
    }
  }
  NULL
}

column_variables <- function(adsl, choices, selected) {
  keep <- intersect(choices, names(adsl))
  if (length(keep) == 0L) keep <- choices[[1L]]
  if (!selected %in% keep) selected <- keep[[1L]]
  teal.picks::variables(choices = keep, selected = selected, multiple = FALSE)
}

make_hyslaw_modules <- function(adsl, adsl_name, adlb_name, suffix) {
  arm_var <- column_variables(adsl, choices = c("TRT01A", "COUNTRY", "RACE", "SEX"), selected = "TRT01A")
  pop_var <- column_variables(adsl, choices = c("SAFFL", "ITTFL"), selected = "SAFFL")
  list(
    tm_g_edish(
      label = sprintf("eDISH (%s)", suffix), adsl_name = adsl_name, adlb_name = adlb_name,
      arm_var = arm_var, population_var = pop_var
    ),
    tm_t_hyslaw(
      label = sprintf("Hy's Law table (%s)", suffix), adsl_name = adsl_name, adlb_name = adlb_name,
      arm_var = arm_var, population_var = pop_var
    )
  )
}

synthetic <- make_synthetic_hyslaw_data(n_extra = 8L, seed = 20260829L)
open_data <- load_open_data()
data_source <- "synthetic"
data_args <- list(ADSL = synthetic$ADSL, ADLB = synthetic$ADLB)
modules_list <- make_hyslaw_modules(synthetic$ADSL, "ADSL", "ADLB", "synthetic")

if (!is.null(open_data)) {
  data_source <- open_data$source %||% "external"
  data_args$ADSL_OPEN <- open_data$ADSL
  data_args$ADLB_OPEN <- open_data$ADLB
  open_label <- if (identical(data_source, "cdisc-pilot")) "CDISC Pilot" else data_source
  modules_list <- c(modules_list, make_hyslaw_modules(open_data$ADSL, "ADSL_OPEN", "ADLB_OPEN", open_label))
}

message(sprintf("Demo open-data source: %s", data_source))
data_args$code <- c(
  "# ADSL / ADLB prepared for tm.hyslaw",
  "# Synthetic fixtures seed eDISH quadrants; public ADaM is exploratory only"
)

app <- teal::init(
  data = do.call(teal.data::teal_data, data_args),
  modules = do.call(teal::modules, c(list(label = "Lab"), modules_list))
)
shinyApp(ui = app$ui, server = app$server)
