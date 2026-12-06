#' @keywords internal
build_hyslaw_code_text <- function(adsl_name,
                                   adlb_name,
                                   arm_var,
                                   population_var,
                                   window_days,
                                   exclude_alp,
                                   compare,
                                   show_total,
                                   table_which) {
  tbl_args <- list(classified = "classified", show_total = isTRUE(show_total))
  fns <- switch(
    table_which,
    elevation = "build_liver_elevation_table",
    both = c("build_hyslaw_table", "build_liver_elevation_table"),
    "build_hyslaw_table"
  )
  tbl_calls <- vapply(fns, format_pkg_call, character(1L), args = tbl_args, raw_args = "classified")
  classify_call <- format_classify_code(
    adsl_name, adlb_name, arm_var, population_var, window_days, exclude_alp, compare
  )
  paste(c(classify_call, tbl_calls), collapse = "\n")
}


#' @keywords internal
ui_t_hyslaw <- function(id, ...) {
  ns <- shiny::NS(id)
  a <- list(...)
  hyslaw_module_layout(
    ns = ns,
    output_tags = list(
      shiny::uiOutput(ns("table_or_message")),
      shiny::uiOutput(ns("elevation_or_message")),
      shiny::tags$hr(),
      shiny::h4("Notable subject listing"),
      shiny::tableOutput(ns("listing"))
    ),
    encoding = hyslaw_common_encodings(
      ns = ns,
      a = a,
      after_common = shiny::tagList(
        shiny::radioButtons(
          ns("table_which"), "Tables",
          choices = c("Peak quadrants + concurrent" = "review", "Nested elevations" = "elevation", "Both" = "both"),
          selected = a$table_which
        ),
        shiny::checkboxInput(ns("show_total"), "Show Total column", value = isTRUE(a$show_total))
      )
    )
  )
}


#' @keywords internal
srv_t_hyslaw <- function(id,
                         data,
                         adsl_name = "ADSL",
                         adlb_name = "ADLB",
                         arm_var,
                         population_var,
                         population_value = "Y",
                         window_days = 14,
                         exclude_alp = TRUE,
                         compare = ">=",
                         show_total = TRUE,
                         table_which = "both") {
  checkmate::assert_class(data, "reactive")

  shiny::moduleServer(id, function(input, output, session) {
    core <- hyslaw_server_core(
      input, output, data, adsl_name, adlb_name,
      arm_var, population_var, population_value, window_days, exclude_alp, compare
    )

    which_r <- shiny::reactive(input$table_which %||% table_which)
    show_review_r <- shiny::reactive(which_r() %in% c("review", "both"))
    show_elev_r <- shiny::reactive(which_r() %in% c("elevation", "both"))

    build_tbl_r <- function(builder, show_r) {
      shiny::reactive({
        shiny::validate(shiny::need(!core$no_data_r(), "No laboratory records available."))
        shiny::req(show_r())
        builder(classified = core$classified_r(), show_total = isTRUE(input$show_total))
      })
    }
    table_r <- build_tbl_r(build_hyslaw_table, show_review_r)
    elevation_r <- build_tbl_r(build_liver_elevation_table, show_elev_r)

    output$table_or_message <- shiny::renderUI({
      if (isTRUE(core$no_data_r())) {
        return(teal.widgets::white_small_well(shiny::div(shiny::tags$strong("No laboratory records available."))))
      }
      if (!isTRUE(show_review_r())) return(NULL)
      teal.widgets::table_with_settings_ui(session$ns("table_out"))
    })

    output$elevation_or_message <- shiny::renderUI({
      if (isTRUE(core$no_data_r()) || !isTRUE(show_elev_r())) return(NULL)
      shiny::tagList(shiny::tags$hr(), teal.widgets::table_with_settings_ui(session$ns("elevation_out")))
    })

    teal.widgets::table_with_settings_srv(id = "table_out", table_r = table_r)
    teal.widgets::table_with_settings_srv(id = "elevation_out", table_r = elevation_r)

    output$listing <- shiny::renderTable({
      if (isTRUE(core$no_data_r())) NULL else hyslaw_listing(classified = core$classified_r(), which = "notable")
    })

    source_code_r <- shiny::reactive({
      build_hyslaw_code_text(
        adsl_name = adsl_name, adlb_name = adlb_name,
        arm_var = core$arm_name_r(), population_var = core$population_name_r(),
        window_days = input$window_days %||% window_days,
        exclude_alp = isTRUE(input$exclude_alp),
        compare = input$compare %||% compare,
        show_total = isTRUE(input$show_total),
        table_which = which_r()
      )
    })

    teal.widgets::verbatim_popup_srv(id = "rcode", verbatim_content = source_code_r, title = "Hy's Law table - R Code")

    list(table = table_r, elevation = elevation_r, classified = core$classified_r, no_data = core$no_data_r)
  })
}


#' teal Module: Hy's Law summary table and notable listing
#'
#' @inheritParams tm_g_edish
#' @param show_total Initial Total-column setting.
#' @param table_which `"review"`, `"elevation"`, or `"both"`.
#'
#' @return A `teal` module object.
#'
#' @examples
#' synth <- make_synthetic_hyslaw_data(n_extra = 0L, seed = 1L)
#' data <- teal.data::teal_data(ADSL = synth$ADSL, ADLB = synth$ADLB)
#' app <- teal::init(
#'   data = data,
#'   modules = teal::modules(
#'     tm_t_hyslaw(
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
tm_t_hyslaw <- function(label = "Hy's Law table",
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
                        show_total = TRUE,
                        table_which = c("both", "review", "elevation"),
                        group_vars = NULL,
                        population_choices = NULL) {
  compare <- match.arg(compare)
  table_which <- match.arg(table_which)
  checkmate::assert_flag(show_total)
  new_hyslaw_module(
    label = label, server = srv_t_hyslaw, ui = ui_t_hyslaw,
    adsl_name = adsl_name, adlb_name = adlb_name,
    arm_var = arm_var, population_var = population_var, population_value = population_value,
    window_days = window_days, exclude_alp = exclude_alp, compare = compare,
    group_vars = group_vars, population_choices = population_choices,
    fn_name = "tm_t_hyslaw",
    extra_ui_args = list(show_total = show_total, table_which = table_which),
    user_env = rlang::caller_env()
  )
}
