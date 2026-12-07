visServer <- function(id, DataModelState, ResultsState) {
  shiny::moduleServer(id, function(input, output, session) {
    # Render plotting functions
    output[["CreatePlotBoxUI"]] <- shiny::renderUI({
      shiny::actionButton("VIS-CreatePlotBox", "Create plot")
    })

    output[["CreatePlotScatterUI"]] <- shiny::renderUI({
      shiny::actionButton("VIS-CreatePlotScatter", "Create plot")
    })
    output[["CreatePlotLineUI"]] <- shiny::renderUI({
      shiny::actionButton("VIS-CreatePlotLine", "Create plot")
    })
    output[["CreatePlotHistUI"]] <- shiny::renderUI({
      shiny::actionButton("VIS-CreatePlotHist", "Create plot")
    })

    # Render model plots
    output[["CreateModelBoxUI"]] <- shiny::renderUI({
      shiny::req(!is.null(DataModelState$df))
      shiny::req(is.data.frame(DataModelState$df))
      if (inherits(DataModelState$formula, c("LinearFormula", "GeneralisedLinearFormula", "LinearMixedFormula"))) {
        message <- check_visualization2(DataModelState)
        if (!is.null(message)) return()
        shiny::actionButton("VIS-CreateModelBox", "Plot model")
      }
    })
    output[["CreateModelScatterUI"]] <- shiny::renderUI({
      shiny::req(!is.null(DataModelState$df))
      shiny::req(is.data.frame(DataModelState$df))
      if (inherits(DataModelState$formula, c("LinearFormula", "GeneralisedLinearFormula", "LinearMixedFormula"))) {
        message <- check_visualization2(DataModelState)
        if (!is.null(message)) return()
        shiny::actionButton("VIS-CreateModelScatter", "Plot model")
      }
    })
    output[["CreateModelLineUI"]] <- shiny::renderUI({
      shiny::req(!is.null(DataModelState$df))
      shiny::req(is.data.frame(DataModelState$df))
      if (inherits(DataModelState$formula, c("LinearFormula", "GeneralisedLinearFormula", "LinearMixedFormula"))) {
        message <- check_visualization2(DataModelState)
        if (!is.null(message)) return()
        shiny::actionButton("VIS-CreateModelLine", "Plot model")
      }
    })
    # Render axis limits
    output[["XRangeUI"]] <- shiny::renderUI({
      shiny::req(!is.null(DataModelState$df))
      shiny::req(is.data.frame(DataModelState$df))
      shiny::req(input$xVar)

      vcp <- input$VisConditionedPanels
      if(!is.null(vcp) && vcp == "Histograms") return()
      x <- input$xVar
      df <- DataModelState$df
      if (is.numeric(df[, x])) {
        x_min <- min(df[[x]], na.rm = TRUE)
        padded_min <- x_min * 0.5 # Needed for boxplots
        x_max <- max(df[[x]], na.rm = TRUE)
        padded_max <- x_max * 1.25
        return(
          shiny::sliderInput(
            "VIS-XRange",
            "Select range for x axis:",
            min = padded_min,
            max = padded_max,
            value = c(padded_min, padded_max)
          )
        )
      } else {
        choices <- unique(df[[x]])
        return(
          shinyWidgets::sliderTextInput(
            "VIS-XRange",
            "Select range for x axis:",
            selected = c(choices[1], choices[length(choices)]),
            choices = choices
          )
        )
      }
    })
    output[["YRangeUI"]] <- shiny::renderUI({
      shiny::req(!is.null(DataModelState$df))
      shiny::req(is.data.frame(DataModelState$df))
      shiny::req(input$yVar)
      vcp <- input$VisConditionedPanels
      if(!is.null(vcp) && vcp == "Histograms") return()
      y <- input$yVar
      df <- DataModelState$df
      if (is.numeric(df[, y])) {
        y_min <- min(df[[y]], na.rm = TRUE)
        padded_min <- y_min * 0.95
        y_max <- max(df[[y]], na.rm = TRUE)
        padded_max <- y_max * 1.05
        return(
          shiny::sliderInput(
            "VIS-YRange",
            "Select range for y axis:",
            min = padded_min,
            max = padded_max,
            value = c(padded_min, padded_max)
          )
        )
      } else {
        choices <- unique(df[[y]])
        return(
          shinyWidgets::sliderTextInput(
            "VIS-YRange",
            "Select range for x axis:",
            selected = c(choices[1], choices[length(choices)]),
            choices = choices
          )
        )
      }
    })
    output[["TypeXUI"]] <- shiny::renderUI({
      shiny::req(!is.null(DataModelState$df))
      shiny::req(is.data.frame(DataModelState$df))
      vcp <- input$VisConditionedPanels 
      if(!is.null(vcp) && vcp == "Histograms") return()
      htmltools::div(
        shiny::radioButtons("VIS-xType", "Type of x",
          choices = c(
            factor = "factor",
            numeric = "numeric"
          ),
          selected = "factor"
        ))
    })
    output[["ConstraintsUI"]] <- shiny::renderUI({
      shiny::req(!is.null(DataModelState$df))
      shiny::req(is.data.frame(DataModelState$df))
      vcp <- input$VisConditionedPanels 
      if(!is.null(vcp) && vcp == "Histograms") return()
      htmltools::div(
        shiny::uiOutput("VIS-TypeXUI"),
        shiny::uiOutput("VIS-XRangeUI"),
        shiny::uiOutput("VIS-YRangeUI"),
        class = "card card-body d-block mt-2"
      )
    })

    # Render x and y shiny::selectInput
    output[["yVarUI"]] <- shiny::renderUI({
      message <- check_visualization1(DataModelState)
      if (!is.null(message)) {
        return(
          info_div(message)
        )
      }
      shiny::req(!is.null(DataModelState$df))
      shiny::req(is.data.frame(DataModelState$df))
      colnames <- names(DataModelState$df)
      tooltip <- "Select the value of the Y variable"
      htmltools::div(
        shiny::tags$label(
          "Dependent Variable",
          class = "tooltip",
          title = tooltip,
          `data-toggle` = "tooltip"
        ),
        shiny::selectInput(
          inputId = paste0("VIS-yVar"),
          label = "Y Variable",
          choices = colnames[1:length(colnames)],
          selected = NULL
        ),
        shiny::textInput("VIS-yaxisText", "Y axis label", value = "y label")
      )
    })
    output[["xVarUI"]] <- shiny::renderUI({
      shiny::req(!is.null(DataModelState$df))
      shiny::req(is.data.frame(DataModelState$df))
      vcp <- input$VisConditionedPanels
      if(!is.null(vcp) && vcp == "Histograms") return()
      colnames <- names(DataModelState$df)
      tooltip <- "Select the value of the X variable"
      htmltools::div(
        shiny::tags$label(
          "Dependent Variable",
          class = "tooltip",
          title = tooltip,
          `data-toggle` = "tooltip"
        ),
        shiny::selectInput(
          inputId = paste0("VIS-xVar"),
          label = "X Variable",
          choices = colnames[1:length(colnames)],
          selected = NULL
        ),
        shiny::textInput("VIS-xaxisText", "X axis label", value = "x label"),
      )
    })
    output[["VariableUI"]] <- shiny::renderUI({
      vcp <- input$VisConditionedPanels 
      if(!is.null(vcp) && vcp == "Histograms") {
        htmltools::div(
          shiny::uiOutput("VIS-yVarUI"),
          class = "card card-body d-block mt-2"
        )
      } else {
        htmltools::div(
          shiny::uiOutput("VIS-xVarUI"),
          shiny::uiOutput("VIS-yVarUI"),
          class = "card card-body d-block mt-2"
        )
      }
    })

    output[["colUI"]] <- shiny::renderUI({
      shiny::req(!is.null(DataModelState$df))
      shiny::req(is.data.frame(DataModelState$df))

      vcp <- input$VisConditionedPanels
      if(!is.null(vcp) && vcp == "Histograms") return()

      colnames <- c("", names(DataModelState$df))
      tooltip <- "Select a variable  for the colour variable. By chosing this groups are formed based on the unique entries in this column. Thereby, each entry gets its own colour to distinguish the groups. Dependent on the plot type either the lines, dots or the frame of the boxes are labelled"
      htmltools::div(
        shiny::tags$label(
          "Dependent Variable",
          class = "tooltip",
          title = tooltip,
          `data-toggle` = "tooltip"
        ),
        shiny::selectInput(
          inputId = paste0("VIS-col"),
          label = "Colour Variable",
          choices = colnames[1:length(colnames)],
          selected = character(0)
        ),
        shiny::textInput("VIS-legendTitleCol", "Legend title for colour", value = "Title colour"),
        shiny::selectInput("VIS-theme", "Choose a 'colour' theme",
          c(
            "Accent" = "Accent",
            "Dark2" = "Dark2",
            "Paired" = "Paired",
            "Pastel1" = "Pastel1",
            "Pastel2" = "Pastel2",
            "Set1" = "Set1",
            "Set2" = "Set2",
            "Set3" = "Set3"
          ),
          selectize = TRUE
        ),
        class = "card card-body d-block mt-2"
      )
    })
    output[["fillUI"]] <- shiny::renderUI({
      shiny::req(!is.null(DataModelState$df))
      shiny::req(is.data.frame(DataModelState$df))

      vcp <- input$VisConditionedPanels
      if(!is.null(vcp) && vcp %in% c("Lineplot", "Scatterplot")) return()
      colnames <- c("", names(DataModelState$df))
      tooltip <- "Select a variable  for the fill variable. By chosing this groups are formed based on the unique entries in this column. Thereby, each entry gets its own colour to distinguish the groups."
      htmltools::div(
        shiny::tags$label(
          "Dependent Variable",
          class = "tooltip",
          title = tooltip,
          `data-toggle` = "tooltip"
        ),
        shiny::selectInput(
          inputId = paste0("VIS-fill"),
          label = "Fill Variable",
          choices = colnames[1:length(colnames)],
          selected = NULL
        ),
        shiny::textInput("VIS-legendTitleFill", "Legend title for fill", value = "Title fill"),
        shiny::selectInput("VIS-themeFill", "Choose a 'fill' theme",
          c(
            "BuGn" = "BuGn",
            "PuRd" = "PuRd",
            "YlOrBr" = "YlOrBr",
            "Greens" = "Greens",
            "GnBu" = "GnBu",
            "Reds" = "Reds",
            "Oranges" = "Oranges",
            "Greys" = "Greys"
          ),
          selectize = FALSE
        ),
        class = "card card-body d-block mt-2",
      )
    })
    output[["histUI"]] <- shiny::renderUI({
      shiny::req(!is.null(DataModelState$df))
      shiny::req(is.data.frame(DataModelState$df))

      vcp <- input$VisConditionedPanels
      if(!is.null(vcp) && vcp != "Histograms") return()
      htmltools::div(
        shiny::sliderInput(
          "VIS-bins",
          "Select number of bins:",
          min = 1,
          max = 100, # TODO: determine reasonanble max
          value = 30
        ),
        shiny::radioButtons("VIS-frequency_or_density", "frequency or density",
          choices = c(frequency = "frequency", density = "density"),
          selected = "frequency"
        ),
        class = "card card-body d-block mt-2"
      )
    })

    output[["facetByUI"]] <- shiny::renderUI({
      shiny::req(!is.null(DataModelState$df))
      shiny::req(is.data.frame(DataModelState$df))
      colnames <- c("", names(DataModelState$df))
      tooltip <- "Split plot in panels based on which variable"
      htmltools::div(
        shiny::tags$label(
          "Dependent Variable",
          class = "tooltip",
          title = tooltip,
          `data-toggle` = "tooltip"
        ),
        shiny::selectInput(
          inputId = paste0("VIS-facetBy"),
          label = "Split Variable",
          choices = colnames[1:length(colnames)],
          selected = NULL
        )
      )
    })
    output[["facetScalesUI"]] <- shiny::renderUI({
      shiny::req(!is.null(DataModelState$df))
      shiny::req(is.data.frame(DataModelState$df))
      colnames <- c("", names(DataModelState$df))
      tooltip <- "Do you want to scale the Y axis"
      htmltools::div(
        shiny::tags$label(
          "Dependent Variable",
          class = "tooltip",
          title = tooltip,
          `data-toggle` = "tooltip"
        ),
        shiny::radioButtons(
          "VIS-facetScales",
          "Scaling of y axis",
          choices = c(
            free = "free",
            fixed = "fixed"
          ),
          selected = "free"
        )
      )
    })
    output[["facetUI"]] <- shiny::renderUI({
      shiny::req(!is.null(DataModelState$df))
      shiny::req(is.data.frame(DataModelState$df))
      htmltools::div(
        shiny::uiOutput("VIS-facetByUI"),
        shiny::uiOutput("VIS-facetScalesUI"),
        class = "card card-body d-block mt-2"
      )
    })

    # Plot stuff
    plotFct <- function(method) {
      print_req(is.data.frame(DataModelState$df), "The dataset is missing")
      vis <- get_visualisation()$new(
        df = DataModelState$df, x = input$xVar, y = input$yVar,
        method = method,
        xlabel = input$xaxisText, type_of_x = input$xType,
        ylabel = input$yaxisText,
        colour_var = input$col, colour_legend_title = input$legendTitleCol,
        colour_theme = input$theme,
        fill_var = input$fill, fill_legend_title = input$legendTitleFill,
        fill_theme = input$themeFill,
        facet_var = input$facetBy, facet_y_scaling = input$facetScales,
        xrange = input$XRange, yrange = input$YRange,
        width = input$widthPlot, height = input$heightPlot, resolution = input$resPlot
      )

      p <- try({
        vis$validate()
        pl <- vis$eval(ResultsState)
      }, silent = TRUE)
    }

    shiny::observeEvent(input$CreatePlotBox, {
      print_req(is.data.frame(DataModelState$df), "The dataset is missing")
      plotFct("box")
    })

    shiny::observeEvent(input$CreatePlotScatter, {
      print_req(is.data.frame(DataModelState$df), "The dataset is missing")
      plotFct("dot")
    })

    shiny::observeEvent(input$CreatePlotLine, {
      print_req(is.data.frame(DataModelState$df), "The dataset is missing")
      plotFct("line")
    })

    shiny::observeEvent(input$CreatePlotHist, {
      print_req(is.data.frame(DataModelState$df), "The dataset is missing")
      vis <- get_hist()$new(
        df = DataModelState$df, y = input$yVar, ylabel = input$yaxisText,
        fill_var = input$fill, fill_legend_title = input$legendTitleFill, fill_theme = input$themeFill,
        facet_var = input$facetBy, facet_y_scaling = input$facetScales,
        frequency_or_density = input$frequency_or_density, bins = input$bins,
        width = input$widthPlot, height = input$heightPlot, resolution = input$resPlot
      )
      p <- try({
        vis$validate()
        pl <- vis$eval(ResultsState)
      }, silent = TRUE)
    })

    # Plot model
    plot_model_fct <- function(method) {
      print_req(is.data.frame(DataModelState$df), "The dataset is missing")
      print_form(DataModelState$formula)
      vis <- get_visualisation_model()$new(
        df = DataModelState$df, formula = DataModelState$formula,
        layer = method
      )

      p <- try({
        vis$validate()
        pl <- vis$eval(ResultsState)
        shiny::exportTestValues(
          plot = pl
        )
      }, silent = TRUE)
      if (inherits(p, "try-error")) {
        return()
      }
    }

    shiny::observeEvent(input$CreateModelBox, {
      print_req(is.data.frame(DataModelState$df), "The dataset is missing")
      plot_model_fct("box")
    })

    shiny::observeEvent(input$CreateModelScatter, {
      print_req(is.data.frame(DataModelState$df), "The dataset is missing")
      plot_model_fct("dot")
    })

    shiny::observeEvent(input$CreateModelLine, {
      print_req(is.data.frame(DataModelState$df), "The dataset is missing")
      plot_model_fct("line")
    })

  })
}
