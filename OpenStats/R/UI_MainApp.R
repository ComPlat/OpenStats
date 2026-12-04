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
  shiny::fluidPage(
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
    shiny::sidebarLayout(
      shiny::sidebarPanel(
        htmltools::div(
          style = "display: flex; align-items: center; gap: 6px;",
          shiny::actionButton(
            "docu",
            label = NULL,
            icon = shiny::icon("question-circle")
          ),
          shiny::tags$button(
            type = "button",
            class = "btn btn-default",
            title = "Dark mode",
            onclick = "document.documentElement.classList.toggle('openstats-dark')",
            shiny::icon("moon")
          ),
          htmltools::tagAppendAttributes(
            shiny::selectInput(
              "GUIDE-path", label = NULL,
              choices = c("Guide me ..." = "", click_path_titles_V1_2),
              selectize = FALSE, width = "170px"
            ),
            style = "margin-bottom: 0;"
          ),
          shiny::uiOutput("message_log_btn"),
          shiny::textOutput("running_status"),
          shiny::actionButton(
            "confirm_stop", "Stop process",
            icon = shiny::icon("spinner", class = "fa-spin", style = "color: #007BFF;"),
            class = "btn-danger"
          )
        ),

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
          class = "sidebar-section",
          shiny::conditionalPanel(
            condition = "input.conditionedPanels == 'Data'",
            uploadUIField,
            shiny::uiOutput("summaryUI"),
            shiny::tags$hr()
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
      shiny::mainPanel(
        shiny::tabsetPanel(
          shiny::tabPanel(
            "Data",
            DT::DTOutput("df")
          ),
          shiny::tabPanel(
            "DataWrangling",
            OperatorEditorUI("OP")
          ),
          shiny::tabPanel(
            "Visualisation",
            visUI("VIS")
          ),
          shiny::tabPanel(
            "Assumption",
            assUI("ASS")
          ),
          shiny::tabPanel(
            "Tests",
            testsUI("TESTS")
          ),
          shiny::tabPanel(
            "Dose Response analysis",
            DoseResponseUI("DOSERESPONSE")
          ),
          shiny::tabPanel(
            "History",
            HistoryEditorUI("HISTORY")
          ),
          shiny::tabPanel(
            "Chat",
            ChatUI("CHAT")
          ),
          id = "conditionedPanels"
        ),
        resultsUI("RESULTS")
      )
    ),
    FormulaEditorModalUI("FO")
  )
}
# nocov end ui-scaffold
