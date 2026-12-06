#' @keywords internal
build_edish_code_text <- function(adsl_name,
                                  adlb_name,
                                  arm_var,
                                  population_var,
                                  window_days,
                                  exclude_alp,
                                  compare,
                                  which,
                                  color_by,
                                  log_axes,
                                  facet,
                                  annotate_quadrants,
                                  mark_potential) {
  plot_args <- list(
    classified = "classified", which = which, color_by = color_by, log_axes = log_axes,
    facet = facet, annotate_quadrants = annotate_quadrants, mark_potential = mark_potential
  )
  paste(
    format_classify_code(adsl_name, adlb_name, arm_var, population_var, window_days, exclude_alp, compare),
    format_pkg_call("plot_edish_interactive", plot_args, raw_args = "classified"),
    "# Static ggplot2 figure for scripts or reports:",
    format_pkg_call("plot_edish", plot_args, raw_args = "classified", prefix = "# "),
    sep = "\n"
  )
}


#' @keywords internal
ui_g_edish <- function(id, ...) {
  ns <- shiny::NS(id)
  a <- list(...)
  hyslaw_module_layout(
    ns = ns,
    output_tags = list(
      plotly::plotlyOutput(ns("edish_plot"), height = "560px"),
      shiny::uiOutput(ns("edish_caption"))
    ),
    encoding = hyslaw_common_encodings(
      ns = ns,
      a = a,
      after_arm = shiny::tagList(
        shiny::tags$p(class = "help-block", "Default: one panel colored by group (arm imbalance). Facet is optional."),
        shiny::radioButtons(
          ns("which"), "Plot",
          choices = c(
            "eDISH (ALT or AST / ULN)" = "edish",
            "mDISH (peak / baseline)" = "mdish",
            "Cholestatic (ALP / ULN)" = "cholestatic"
          ),
          selected = a$which
        )
      ),
      after_common = shiny::tagList(
        shiny::radioButtons(
          ns("color_by"), "Color points by",
          choices = c("Group variable" = "arm", "Screening quadrant" = "quadrant"),
          selected = a$color_by
        ),
        shiny::checkboxInput(ns("facet"), "Facet by group variable", value = isTRUE(a$facet)),
        shiny::checkboxInput(
          ns("annotate_quadrants"), "Label quadrants on the plot", value = isTRUE(a$annotate_quadrants)
        ),
        shiny::checkboxInput(
          ns("mark_potential"), "Circle biochemical potential / concurrent cases", value = isTRUE(a$mark_potential)
        ),
        shiny::checkboxInput(ns("log_axes"), "Log10 axes", value = isTRUE(a$log_axes))
      )
    )
  )
}


#' @keywords internal
srv_g_edish <- function(id,
                        data,
                        adsl_name = "ADSL",
                        adlb_name = "ADLB",
                        arm_var,
                        population_var,
                        population_value = "Y",
                        window_days = 14,
                        exclude_alp = TRUE,
                        compare = ">=",
                        which = "edish",
                        color_by = "arm",
                        facet = FALSE,
                        annotate_quadrants = TRUE,
                        mark_potential = TRUE,
                        log_axes = TRUE) {
  checkmate::assert_class(data, "reactive")

  shiny::moduleServer(id, function(input, output, session) {
    core <- hyslaw_server_core(
      input, output, data, adsl_name, adlb_name,
      arm_var, population_var, population_value, window_days, exclude_alp, compare
    )

    plot_opts_r <- shiny::reactive({
      list(
        which = input$which %||% which,
        color_by = input$color_by %||% color_by,
        log_axes = isTRUE(input$log_axes),
        facet = isTRUE(input$facet),
        annotate_quadrants = isTRUE(input$annotate_quadrants),
        mark_potential = isTRUE(input$mark_potential)
      )
    })

    plot_r <- shiny::reactive({
      shiny::validate(shiny::need(!core$no_data_r(), "No laboratory records available."))
      do.call(plot_edish, c(list(classified = core$classified_r()), plot_opts_r()))
    })

    plotly_r <- shiny::reactive({
      shiny::validate(shiny::need(!core$no_data_r(), "No laboratory records available."))
      do.call(plot_edish_interactive, c(list(classified = core$classified_r(), show_caption = FALSE), plot_opts_r()))
    })

    caption_r <- shiny::reactive({
      if (isTRUE(core$no_data_r())) return(NULL)
      opts <- plot_opts_r()
      classified <- core$classified_r()
      plot_edish_caption(opts$which, classified, plot_axis_spec(opts$which, classified), opts$mark_potential)
    })

    output$edish_plot <- plotly::renderPlotly(plotly_r())
    output$edish_caption <- shiny::renderUI({
      cap <- caption_r()
      if (is.null(cap)) return(NULL)
      shiny::tags$div(
        style = "margin-top: 8px; font-size: 12px; color: #4D4D4D; line-height: 1.45; white-space: pre-line;",
        cap
      )
    })

    source_code_r <- shiny::reactive({
      do.call(
        build_edish_code_text,
        c(
          list(
            adsl_name = adsl_name, adlb_name = adlb_name,
            arm_var = core$arm_name_r(), population_var = core$population_name_r(),
            window_days = input$window_days %||% window_days,
            exclude_alp = isTRUE(input$exclude_alp),
            compare = input$compare %||% compare
          ),
          plot_opts_r()
        )
      )
    })

    teal.widgets::verbatim_popup_srv(id = "rcode", verbatim_content = source_code_r, title = "eDISH - R Code")

    list(
      plot = plot_r, plotly = plotly_r, caption = caption_r,
      classified = core$classified_r, no_data = core$no_data_r
    )
  })
}


#' teal Module: eDISH / mDISH / cholestatic screening plot
#'
#' @param label Module label.
#' @param adsl_name ADSL dataset name in `teal_data`.
#' @param adlb_name ADLB dataset name.
#' @param arm_var (`teal.picks::variables()`)\cr
#'   Treatment or grouping column on ADSL. `multiple` must be `FALSE`.
#'   The default selection is `TRT01A`. The badge shows the column name.
#'   The menu shows that column's label from the data.
#' @param population_var (`teal.picks::variables()`)\cr
#'   Population flag column on ADSL. `multiple` must be `FALSE`.
#'   The default selection is `SAFFL`. A length-1 character string is deprecated
#'   and still accepted as the selected flag.
#' @param population_value Population flag value to keep. Not shown in the UI.
#' @param group_vars `r lifecycle::badge("deprecated")` Named character vector of
#'   treatment columns, such as `c("Actual Treatment" = "TRT01A")`. Still accepted.
#'   Converted with [lifecycle::deprecate_warn()] to
#'   `teal.picks::variables(choices, selected, multiple = FALSE)`. Prefer `arm_var`.
#' @param population_choices `r lifecycle::badge("deprecated")` Named character vector
#'   of population flag columns. Still accepted and converted the same way.
#'   Prefer `population_var`.
#' @param window_days Default concurrent window.
#' @param exclude_alp Default ALP exclusion.
#' @param compare Default threshold operator, `">="` or `">"`.
#' @param which `"edish"`, `"mdish"`, or `"cholestatic"`.
#' @param color_by `"arm"` or `"quadrant"`.
#' @param facet Default faceting.
#' @param annotate_quadrants Default corner labels.
#' @param mark_potential Default red-circle overlay.
#' @param log_axes Default log-axis setting.
#'
#' @return A `teal` module object.
#'
#' @examples
#' synth <- make_synthetic_hyslaw_data(n_extra = 0L, seed = 1L)
#' data <- teal.data::teal_data(ADSL = synth$ADSL, ADLB = synth$ADLB)
#' app <- teal::init(
#'   data = data,
#'   modules = teal::modules(
#'     tm_g_edish(
#'       arm_var = teal.picks::variables(
#'         choices = c("TRT01A", "SEX", "RACE", "COUNTRY"),
#'         selected = "TRT01A",
#'         multiple = FALSE
#'       ),
#'       population_var = teal.picks::variables(
#'         choices = c("SAFFL", "ITTFL"),
#'         selected = "SAFFL",
#'         multiple = FALSE
#'       )
#'     )
#'   )
#' )
#' if (interactive()) {
#'   shiny::shinyApp(app$ui, app$server)
#' }
#'
#' @export
tm_g_edish <- function(label = "eDISH plot",
                       adsl_name = "ADSL",
                       adlb_name = "ADLB",
                       arm_var = teal.picks::variables(
                         choices = c("TRT01A", "TRT01P", "ARM", "SEX", "RACE", "COUNTRY"),
                         selected = "TRT01A",
                         multiple = FALSE
                       ),
                       population_var = teal.picks::variables(
                         choices = c("SAFFL", "ITTFL"),
                         selected = "SAFFL",
                         multiple = FALSE
                       ),
                       population_value = "Y",
                       window_days = 14,
                       exclude_alp = TRUE,
                       compare = c(">=", ">"),
                       which = c("edish", "mdish", "cholestatic"),
                       color_by = c("arm", "quadrant"),
                       facet = FALSE,
                       annotate_quadrants = TRUE,
                       mark_potential = TRUE,
                       log_axes = TRUE,
                       group_vars = NULL,
                       population_choices = NULL) {
  compare <- match.arg(compare)
  which <- match.arg(which)
  color_by <- match.arg(color_by)
  for (nm in c("facet", "annotate_quadrants", "mark_potential", "log_axes")) {
    checkmate::assert_flag(get(nm), .var.name = nm)
  }
  new_hyslaw_module(
    label = label, server = srv_g_edish, ui = ui_g_edish,
    adsl_name = adsl_name, adlb_name = adlb_name,
    arm_var = arm_var, population_var = population_var, population_value = population_value,
    window_days = window_days, exclude_alp = exclude_alp, compare = compare,
    group_vars = group_vars, population_choices = population_choices,
    fn_name = "tm_g_edish",
    extra_ui_args = list(
      which = which, color_by = color_by, facet = facet,
      annotate_quadrants = annotate_quadrants, mark_potential = mark_potential, log_axes = log_axes
    ),
    user_env = rlang::caller_env()
  )
}
