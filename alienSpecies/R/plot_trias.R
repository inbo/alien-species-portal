#' Generic function to call plot/table function from the trias package
#' 
#' @param triasFunction character, plot function to be called from trias package
#' @param df data.frame see e.g. \code{\link[trias]{visualize_pathways_level1}}
#' @param triasArgs list, extra arguments to be passed to the trias plot function
#' @param outputType character, type of output to be displayed;
#' should be one of \code{"plot", "table"}
#' @return list with
#' \itemize{
#' \item plot: ggplotly object, only available if \code{outputType} is "plot"
#' \item data: data.frame used for the plot
#' }
#' 
#' @author mvarewyck
#' @import trias
#' @importFrom plotly ggplotly layout
#' @importFrom INBOtheme theme_inbo
#' @export
plotTrias <- function(triasFunction, df, triasArgs = NULL,
                      outputType = c("plot", "table")) {
  
  
  outputType <- match.arg(outputType)
  
  plotArgs <- list(df = df)
  
  if (!is.null(triasArgs)) {
    if ("region" %in% names(triasArgs)) {
      selectedRegions <- triasArgs$region
      triasArgs$region <- NULL
    }
    plotArgs <- c(plotArgs, triasArgs)
  }
  
  resultFct <- suppressWarnings(do.call(triasFunction, plotArgs))
  
  ## convert to plotly object
  if (outputType == "plot") {
    
    if (all(c("interactive_plot", "data") %in% names(resultFct))) {
      
      list(
        plot = resultFct$interactive_plot, 
        data = resultFct$data
      ) 
      
    } else if (all(c("plot", "data_top_graph") %in% names(resultFct))) {
      if (startsWith(triasFunction, "visualize_pathways_l"))
        list(
          plot = ggplotly(resultFct$plot + INBOtheme::theme_inbo(transparent = TRUE), tooltip = "y") %>%
            plotly::layout(xaxis = list(tickangle = "auto")), 
          data = resultFct$data_top_graph
        ) 
      else list(
        plot = ggplotly(resultFct$plot + INBOtheme::theme_inbo(transparent = TRUE)) %>%
          plotly::layout(xaxis = list(tickangle = "auto")), 
        data = resultFct$data_top_graph
      ) 
      
    } else if (all(c("plot", "output") %in% names(resultFct))) {
      
      myPlot <- ggplotly(resultFct$plot + INBOtheme::theme_inbo(transparent = TRUE))
      
      if (triasFunction == "apply_gam") {
        
        newLabels <- sapply(3:0, function(i)
          translate(paste0("gam_", i))$title)
        names(newLabels) <- as.character(3:0)
        
        # Ensure Observations vs Occupancy label is distinct
        yLabel <- if (identical(triasArgs$y_var, "obs")) {
          lbl <- translate("number_of_observations")$title
          if (is.null(lbl) || !nzchar(lbl) || identical(lbl, "number_of_observations")) "Number of observations" else lbl
        } else {
          triasArgs$y_label
        }
        
        # Line 1: "<Metric> GAM - <i><Species></i>" (split onto 2 lines if > 52 chars)
        plainLine1 <- paste0(yLabel, " GAM - ", triasArgs$name)
        line1 <- if (nchar(plainLine1) > 52) {
          paste0(yLabel, " GAM<br><i>", triasArgs$name, "</i>")
        } else {
          paste0(yLabel, " GAM - <i>", triasArgs$name, "</i>")
        }
        
        # Filter & Period/Region parts (kept grammatically distinct: bias correction vs. spatial subset)
        hasBias <- !is.null(triasArgs$baseline_var)
        hasProt <- all(resultFct$output$protected)
        
        protTxt <- translate("inProtectedAreas")$title
        if (is.null(protTxt) || !nzchar(protTxt) || identical(protTxt, "inProtectedAreas")) {
          protTxt <- "in protected areas"
        }
        
        filterTxt <- if (hasBias && hasProt) {
          paste0(translate("correctBias")$title, ", ", protTxt)
        } else if (hasBias) {
          translate("correctBias")$title
        } else if (hasProt) {
          paste0(toupper(substr(protTxt, 1, 1)), substr(protTxt, 2, nchar(protTxt)))
        } else {
          ""
        }
        
        regionTxt <- if (all(c("flanders", "wallonia", "brussels") %in% selectedRegions)) {
          translate("Belgi\u00EB")$title
        } else {
          paste(translate(selectedRegions)$title, collapse = ", ")
        }
        
        periodRegionTxt <- paste0(
          "from ", min(df$year, na.rm = TRUE), " to ", max(df$year, na.rm = TRUE),
          " in ", regionTxt
        )
        
        # Combine filterTxt + periodRegionTxt, splitting onto separate lines if > 52 chars
        detailsLines <- if (nzchar(filterTxt)) {
          combinedDetails <- paste0(filterTxt, " - ", periodRegionTxt)
          if (nchar(combinedDetails) > 52) {
            c(filterTxt, periodRegionTxt)
          } else {
            combinedDetails
          }
        } else {
          periodRegionTxt
        }
        
        # Wrap any remaining detail line still longer than 55 chars cleanly at word boundaries
        detailsLines <- unlist(lapply(detailsLines, function(ln) {
          if (nchar(ln) > 55) strwrap(ln, width = 55) else ln
        }))
        
        allLines <- c(strsplit(line1, "<br>", fixed = TRUE)[[1]], detailsLines)
        wrappedTitle <- paste(allLines, collapse = "<br>")
        
        # Generous top margin so multi-line titles never crowd the plot area
        nLines <- length(allLines)
        topMargin <- 44 + (nLines * 18)
        
        # Update title and y-axis label
        myPlot <- myPlot %>% plotly::layout(
          title = list(
            text = wrappedTitle,
            font = list(size = 11.5),
            xref = "container",
            x = 0.5,
            xanchor = "center",
            y = 0.97,
            yanchor = "top"
          ),
          yaxis = list(title = yLabel, automargin = TRUE),
          xaxis = list(automargin = TRUE),
          margin = list(t = topMargin, l = 65, r = 30, b = 55)
        )
        
        # Center the red GAM status warning inside the plot area so it never clips on the right or top
        if (any(grepl("The status cannot", myPlot$x$data[[2]]$text))) {
          xRange <- range(myPlot$x$data[[1]]$x, na.rm = TRUE)
          yRange <- range(myPlot$x$data[[1]]$y, na.rm = TRUE)
          myPlot$x$data[[2]]$x <- mean(xRange)
          if (diff(yRange) > 0) {
            myPlot$x$data[[2]]$y <- yRange[2] - 0.08 * diff(yRange)
          }
          myPlot$x$data[[2]]$textposition <- "middle center"
          myPlot$x$data[[2]]$hovertext <- NULL
        } else {
          for (i in seq_along(plotly_build(myPlot)$x$data))
            if (!is.null(myPlot$x$data[[i]]$name))
              myPlot$x$data[[i]]$name <- newLabels[match(myPlot$x$data[[i]]$name, names(newLabels))]
        }
        
      }
      
      list(
        plot = myPlot, 
        data = resultFct$output
      )
      
    } else {
      
      list(
        plot = ggplotly(resultFct + INBOtheme::theme_inbo(transparent = TRUE)),
        data = df
      )
      
    }
    
  } else {
    
    list(
      data = resultFct, 
      columnNames = displayName(colnames(resultFct))
    )
    
  }
  
}



#' Shiny module for creating the plot \code{\link{plotTrias}} - server side
#' @inheritParams welcomeSectionServer
#' @inheritParams plotTrias
#' @inheritParams mapCubeServer
#' @param data reactive object, data for \code{\link{plotTrias}}
#' @param translationId character, identifier for the translation file; 
#' by default this is same as \code{triasFunction}
#' @param triasArgs reactive object, extra plot arguments to be passed to the 
#' trias package
#' @param filters reactive character vector, additional filters for the TRIAS plot to 
#' be dipslayed
#' @param maxDate reactive date, maximum observation date for printing in description
#' @return no return value
#' 
#' @author mvarewyck
#' @import shiny
#' @import trias
#' @export
plotTriasServer <- function(id, data, triasFunction, 
                            translationId = triasFunction, triasArgs = NULL,
                            filters = reactive(NULL), maxDate = reactive(NULL), outputType = c("plot", "table"),
                            dashReport = NULL, triggerReport = reactive(NULL), fullData = NULL) {
  
  # For R CMD check
  protected <- NULL
  
  outputType <- match.arg(outputType)
  
  
  moduleServer(id,
               function(input, output, session) {
                 
                 ns <- session$ns
                 
                 tmpTranslation <- reactive(translate(translationId))
                 
                 output$titlePlotTrias <- renderUI(h3(HTML(tmpTranslation()$title)))
                 
                 description <- reactive({
                   
                   decodeText(text = tmpTranslation()$description,
                              params = list(maxDate = format(maxDate(), "%d/%m/%Y")))
                   
                 })
                 
                 output$descriptionPlotTrias <- renderUI(HTML(description()))
                 
                 
                 output$filters <- renderUI({
                   
                   if (!is.null(filters())) {
                     filters <- filters()
                     wellPanel(
                       fluidRow(lapply(names(filters), function(iFilter) {
                         if (all(filters[[iFilter]] == "checkbox")) {
                           checkboxInput(inputId = ns(iFilter), 
                                         label = translate(iFilter)$title) 
                         } else {
                           choices <- filters[[iFilter]]
                           names(choices) <- translate(choices)$title
                           column(4, selectInput(inputId = ns(iFilter),
                                                 label = translate(iFilter)$title,
                                                 choices = choices))
                         }
                       }))
                     )
                   }
                   
                 })
                 
                 
                 plotData <- reactive({
                   
                   subData <- data()
                   
                   if (!is.null(input$protectAreas))
                     subData <- subData[protected == input$protectAreas, ]
                   
                   if (!is.null(input$pathway_level1)) {
                     subData <- subData[subData$pathway_level1 %in% translate(input$pathway_level1)$title,]
                   }
                   
                   subData
                   
                 })      
                 
                 
                 plotResult <- plotModuleServer(id = "plotTrias",
                                                plotFunction = "plotTrias",
                                                triasFunction = triasFunction, 
                                                data = plotData,
                                                triasArgs = reactive({
                                                  
                                                  req(plotData())
                                                  
                                                  if (!is.null(triasArgs)) {
                                                    
                                                    initArgs <- triasArgs()
                                                    if (triasFunction == "apply_gam") {
                                                      initArgs$eval_years <- min(plotData()$year, na.rm = TRUE):
                                                        max(plotData()$year, na.rm = TRUE)
                                                      if (!is.null(input$correctBias) && input$correctBias) {
                                                        if (initArgs$y_var == "obs")
                                                          initArgs$baseline_var <- "cobs" else
                                                            initArgs$baseline_var <- "c_ncells"
                                                      }
                                                    }
                                                    if (!is.null(input$regionLevel))
                                                      initArgs$type <- input$regionLevel
                                                    if (!is.null(input$summarizeBy))
                                                      initArgs$response_type <- input$summarizeBy
                                                    if (!is.null(input$pathway_level1)) {
                                                      initArgs$chosen_pathway_level1 <- translate(input$pathway_level1)$title
                                                      if (is.null(fullData)) {
                                                        initArgs$pathways <- {
                                                          levelsP2 <- sort(unique(plotData()$pathway_level2))
                                                          c(grep(translate("unknown")$title, levelsP2, value = TRUE, invert = TRUE), 
                                                            grep(translate("unknown")$title, levelsP2, value = TRUE)
                                                          )          
                                                        }
                                                      } else {
                                                        subData <- fullData()[fullData()$pathway_level1 %in% translate(input$pathway_level1)$title,]
                                                        initArgs$pathways <- {
                                                          levelsP2 <- sort(unique(subData$pathway_level2))
                                                          c(grep(translate("unknown")$title, levelsP2, value = TRUE, invert = TRUE), 
                                                            grep(translate("unknown")$title, levelsP2, value = TRUE)
                                                          )          
                                                        }
                                                      }
                                                    }
                                                    
                                                    initArgs
                                                    
                                                  } else NULL
                                                }),
                                                outputType = outputType
                 )
                 
                 
                 ## Report Objects ##
                 ## -------------- ##
                 
                 observeEvent(triggerReport(), {
                   
                   # Return the static values
                   dashReport[[ns(triasFunction)]] <- c(
                     list(
                       plot = isolate(plotResult()$plot),
                       title = isolate(tmpTranslation()$title),
                       description = isolate(description())
                     ),
                     reactiveValuesToList(input)
                   )
                   
                 })
                 
                 
                 return(dashReport)
                 
               })
  
} 



#' Shiny module for creating the plot \code{\link{plotTrias}} - UI side
#' @param showPlotDefault boolean, whether to show the plot by default;
#' default value is FALSE, i.e. plot hidden in conditionalPanel()
#' @inheritParams plotModuleUI
#' @inheritParams plotTrias
#' @author mvarewyck
#' @import shiny
#' @export
plotTriasUI <- function(id, outputType = c("plot", "table"), showPlotDefault = FALSE, exportGraph = TRUE) {
  
  ns <- NS(id)
  outputType <- match.arg(outputType)
  
  tags$div(class = "container",
           
           actionLink(inputId = ns("linkPlotTrias"), 
                      label = uiOutput(ns("titlePlotTrias"))),
           conditionalPanel(paste("input.linkPlotTrias % 2 ==", (as.numeric(showPlotDefault) + 1) %% 2), 
                            ns = ns,
                            
                            uiOutput(ns("descriptionPlotTrias")),
                            uiOutput(ns("filters")),
                            
                            if (outputType == "plot")
                              plotModuleUI(id = ns("plotTrias")) else
                                tableModuleUI(id = ns("plotTrias")),
                            optionsModuleUI(id = ns("plotTrias"), exportGraph = exportGraph, doWellPanel = FALSE),
                            tags$hr()
                            
           )
  )
  
}