#' @keywords internal
format_classify_code <- function(adsl_name,
                                 adlb_name,
                                 arm_var,
                                 population_var,
                                 window_days,
                                 exclude_alp,
                                 compare) {
  format_pkg_call(
    fn = "classify_hyslaw",
    args = list(
      adsl = adsl_name, adlb = adlb_name, arm_var = arm_var, population_var = population_var,
      window_days = window_days, exclude_alp = exclude_alp, compare = compare
    ),
    raw_args = c("adsl", "adlb"),
    assign = "classified"
  )
}


#' @keywords internal
hyslaw_module_layout <- function(ns, output_tags, encoding) {
  shiny::tagList(
    shinyjs::useShinyjs(),
    teal.widgets::standard_layout(
      output = do.call(teal.widgets::white_small_well, output_tags),
      encoding = encoding,
      forms = shiny::tagList(teal.widgets::verbatim_popup_ui(ns("rcode"), button_label = "Show R Code"))
    )
  )
}


#' @keywords internal
hyslaw_common_encodings <- function(ns, a, after_arm = NULL, after_common = NULL) {
  shiny::tags$div(
    shiny::tags$label("Encodings", class = "text-primary"),
    shiny::tags$div(shiny::tags$label("Treatment / group variable"), hyslaw_picks_ui(ns, "arm_var", a$arm_var)),
    after_arm,
    shiny::tags$div(shiny::tags$label("Population flag"), hyslaw_picks_ui(ns, "population_var", a$population_var)),
    shiny::numericInput(ns("window_days"), "Concurrent window (days)", value = a$window_days, min = 0, step = 1),
    shiny::radioButtons(ns("compare"), "Threshold operator", choices = c(">=" = ">=", ">" = ">"), selected = a$compare),
    shiny::checkboxInput(
      ns("exclude_alp"),
      "Exclude concurrent cases with ALP >= cut in window",
      value = isTRUE(a$exclude_alp)
    ),
    after_common
  )
}


#' @keywords internal
hyslaw_server_core <- function(input,
                               output,
                               data,
                               adsl_name,
                               adlb_name,
                               arm_var,
                               population_var,
                               population_value,
                               window_days,
                               exclude_alp,
                               compare) {
  selectors <- teal.picks::picks_srv(
    id = "",
    picks = list(arm_var = arm_var, population_var = population_var),
    data = data
  )
  bind_variable_badges(output, selectors)

  iv_r <- shiny::reactive({
    iv <- shinyvalidate::InputValidator$new()
    iv$add_rule("window_days", function(value) {
      if (!is.null(value) && (length(value) != 1L || is.na(value) || value < 0)) {
        "Window must be a non-negative number."
      }
    })
    iv$enable()
    iv
  })

  pick_col_r <- function(key, msg) {
    shiny::reactive({
      selected <- selected_column_name(selectors[[key]]())
      shiny::validate(shiny::need(length(selected) == 1L && nzchar(selected), msg))
      selected
    })
  }
  arm_name_r <- pick_col_r("arm_var", "Select a treatment / group variable.")
  population_name_r <- pick_col_r("population_var", "Select a population flag.")

  classified_r <- shiny::reactive({
    teal::validate_inputs(iv_r())
    req_data <- data()
    shiny::validate(
      shiny::need(adsl_name %in% names(req_data), sprintf("Dataset '%s' is missing.", adsl_name)),
      shiny::need(adlb_name %in% names(req_data), sprintf("Dataset '%s' is missing.", adlb_name))
    )
    classify_hyslaw(
      adsl = req_data[[adsl_name]],
      adlb = req_data[[adlb_name]],
      arm_var = arm_name_r(),
      population_var = population_name_r(),
      population_value = population_value,
      window_days = input$window_days %||% window_days,
      exclude_alp = isTRUE(input$exclude_alp),
      compare = input$compare %||% compare
    )
  })

  no_data_r <- shiny::reactive({
    classified <- classified_r()
    isTRUE(classified$empty) || NROW(classified$subjects) == 0L
  })

  list(
    arm_name_r = arm_name_r,
    population_name_r = population_name_r,
    classified_r = classified_r,
    no_data_r = no_data_r
  )
}


#' @keywords internal
new_hyslaw_module <- function(label,
                              server,
                              ui,
                              adsl_name,
                              adlb_name,
                              arm_var,
                              population_var,
                              population_value,
                              window_days,
                              exclude_alp,
                              compare,
                              group_vars,
                              population_choices,
                              fn_name,
                              extra_ui_args,
                              user_env) {
  for (nm in c("label", "adsl_name", "adlb_name", "population_value")) {
    checkmate::assert_string(get(nm), .var.name = nm)
  }
  checkmate::assert_number(window_days, lower = 0, finite = TRUE)
  checkmate::assert_flag(exclude_alp)

  selectors <- migrate_hyslaw_selectors(
    arm_var = arm_var, group_vars = group_vars,
    population_var = population_var, population_choices = population_choices,
    adsl_name = adsl_name, fn_name = fn_name, user_env = user_env
  )
  ui_args <- c(
    list(
      arm_var = selectors$arm_var, population_var = selectors$population_var,
      window_days = window_days, exclude_alp = exclude_alp, compare = compare
    ),
    extra_ui_args
  )
  server_args <- c(list(adsl_name = adsl_name, adlb_name = adlb_name, population_value = population_value), ui_args)
  teal::module(
    label = label, server = server, ui = ui,
    ui_args = ui_args, server_args = server_args, datanames = unique(c(adsl_name, adlb_name))
  )
}
