# nocov start ui-scaffold
main_app_ui <- function() {
  upload_ui_field <- function() {
    if (Sys.getenv("RUN_MODE") != "SERVER") {
      res <- shiny::conditionalPanel(
        condition = "input.conditionedPanels == 'Data'",
        shiny::fileInput("DOWNLOAD-file", "Choose CSV File",
          accept = c(
            "text/csv",
            "text/comma-separated-values,text/plain",
            ".csv",
            ".xlsx"
          )
        )
      )
      return(res)
    }
  }
  uploadUIField <- upload_ui_field()
  toolbar <- htmltools::div(
    class = "d-flex align-items-center flex-wrap gap-2 w-100 fs-6",
    htmltools::span(class = "fs-5 fw-bold text-primary me-3", "OpenStats"),
    htmltools::tagAppendAttributes(
      shiny::selectInput(
        "GUIDE-path", label = NULL,
        choices = c("Guide me ..." = "", click_path_titles_V1_2),
        selectize = FALSE, width = "220px"
      ),
      class = "mb-0"
    ),
    htmltools::div(
      class = "d-flex align-items-center gap-2 ms-auto",
      shiny::textOutput("running_status", inline = TRUE),
      shiny::actionButton(
        "confirm_stop", "Stop process",
        icon = shiny::icon("spinner", class = "fa-spin"),
        class = "btn-danger btn-sm"
      ),
      shiny::uiOutput("message_log_btn"),
      shiny::actionButton(
        "docu",
        label = "Help",
        icon = shiny::icon("circle-question", class = "fa-lg"),
        title = "Documentation"
      )
    )
  )
  bslib::page_sidebar(
    theme = openstats_theme(),
    title = toolbar,
    window_title = "OpenStats",
    fillable = FALSE,
    shinyjs::useShinyjs(),
    htmltools::tagList(
      shiny::includeScript(system.file("www/FileSaver.min.js", package = "OpenStats")),
      shiny::includeScript(system.file("www/html2canvas.min.js", package = "OpenStats")),
      shiny::includeScript(system.file("www/jszip.min.js", package = "OpenStats")),
      shiny::includeScript(system.file("www/download.js", package = "OpenStats")),
      shiny::includeScript(system.file("www/parser.js", package = "OpenStats")),
      shiny::includeScript(system.file("www/expression.js", package = "OpenStats")),
      shiny::includeScript(system.file("www/highlight.js", package = "OpenStats"))
    ),
    shiny::tags$head(
      shiny::includeCSS(system.file("www/styles.css", package = "OpenStats"))
    ),
    sidebar = bslib::sidebar(
      width = 400,
      open = "desktop",

      shiny::uiOutput("OPENFORMULA-open_formula_editor_main"),
      shiny::uiOutput("OPENFORMULA-formulaUI"),
      shiny::uiOutput("OPENSPLITBYGROUP-open_split_by_groupUI"),
      shiny::uiOutput("OPENSPLITBYGROUP-data_splitted"),
      shiny::verbatimTextOutput("OPENSPLITBYGROUP-applied_filter"),

      shiny::uiOutput("active_df"),

      htmltools::div(
        id = "offcanvas",
        shiny::uiOutput("offcanvas_content")
      ),

      htmltools::div(
        class = "mt-2",
        shiny::conditionalPanel(
          condition = "input.conditionedPanels == 'Data'",
          uploadUIField,
          shiny::uiOutput("summaryUI")
        ),
        shiny::conditionalPanel(
          condition = "input.conditionedPanels == 'DataWrangling'",
          OperatorSidebarUI("OP")
        ),
        shiny::conditionalPanel(
          condition = "input.conditionedPanels == 'Visualisation'",
          visSidebarUI("VIS")
        ),
        shiny::conditionalPanel(
          condition = "input.conditionedPanels == 'Assumption'",
          assSidebarUI("ASS")
        ),
        shiny::conditionalPanel(
          condition = "input.conditionedPanels == 'Tests'",
          testsSidebarUI("TESTS")
        ),
        shiny::conditionalPanel(
          condition = "input.conditionedPanels == 'Dose Response analysis'",
          DoseResponseSidebarUI("DOSERESPONSE")
        ),
        shiny::conditionalPanel(
          condition = "input.conditionedPanels == 'History'",
          HistorySidebarUI("HISTORY")
        )
      )
    ),
    bslib::navset_card_underline(
      bslib::nav_panel(
        "Data",
        DT::DTOutput("df", fill = FALSE)
      ),
      bslib::nav_panel(
        "DataWrangling",
        OperatorEditorUI("OP")
      ),
      bslib::nav_panel(
        "Visualisation",
        visUI("VIS")
      ),
      bslib::nav_panel(
        "Assumption",
        assUI("ASS")
      ),
      bslib::nav_panel(
        "Tests",
        testsUI("TESTS")
      ),
      bslib::nav_panel(
        "Dose Response analysis",
        DoseResponseUI("DOSERESPONSE")
      ),
      bslib::nav_panel(
        "History",
        HistoryEditorUI("HISTORY")
      ),
      # Chat hidden for release 1.3
      # bslib::nav_panel(
      #   "Chat",
      #   ChatUI("CHAT")
      # ),
      id = "conditionedPanels"
    ),
    resultsUI("RESULTS"),
    FormulaEditorModalUI("FO")
  )
}

openstats_theme <- function() {
  bslib::bs_theme(
    version = 5,
    preset = "shiny",
    primary = "#900C3F",
    danger = "#900C3F",
    "border-radius" = "0.5rem",
    "font-size-base" = "0.95rem",
    "nav-link-font-weight" = 600
  )
}
# nocov end ui-scaffold
