OperatorSidebarUI <- function(id) {
  shiny::tabPanel(
    "DataWrangling",
    htmltools::div(
      class = "card card-body d-block mt-2",
      shiny::uiOutput(shiny::NS(id, "column_apply"))
    ),
    htmltools::div(
      class = "card card-body d-block mt-2",
      shiny::textInput(shiny::NS(id, "iv"), "Intermediate variable name:", value = "", width = "100%"),
      shiny::actionButton(shiny::NS(id, "run_op_intermediate"), "Store as intermediate result", class = "w-100",
        title = "Run operation and store intermediate results")
    ),
    htmltools::div(
      class = "card card-body d-block mt-2",
      shiny::textInput(shiny::NS(id, "nc"), "New column name:", value = "", width = "100%"),
      shiny::actionButton(shiny::NS(id, "run_op"), "Append as new column", class = "w-100",
        title = "Run operation and append to dataset")
    )
  )
}

OperatorEditorUI <- function(id) {
  ui <- shiny::fluidPage(
    htmltools::div(
      shiny::uiOutput(shiny::NS(id, "builder")),
      class = "card card-body d-block mt-2"
    ),
    shiny::uiOutput(shiny::NS(id, "intermediate_results"))
  )
}
