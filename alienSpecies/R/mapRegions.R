

#' Combine all nesten data for regions summary
#' 
#' Returned object can be used as `data` in \code{\link{createSummaryRegions}}
#' @inheritParams combineNestenData
#' @param nestenBeheerdData sf data.frame, beheerde nesten data 
#' @return data.frame
#' 
#' @author mvarewyck
#' @export
combineVespaData <- function(pointsData, nestenData, nestenBeheerdData) {
  
  ## Individual data
  pointsData$type <- "individual"
  # Columns
  regionVariables <- list(level3Name = "NAAM", level2Name = "provincie", level1Name = "GEWEST")
  for (iName in names(regionVariables))
    names(pointsData)[match(iName, names(pointsData))] <- regionVariables[[iName]]
  # Gewest
  pointsData$GEWEST <- ifelse(pointsData$GEWEST == "Vlaanderen", "flanders", 
    ifelse(pointsData$GEWEST == "Bruxelles", "brussels", 
      ifelse(pointsData$GEWEST == "Wallonie", "wallonia", "")))
  # Provincie
  pointsData$provincie <- ifelse(pointsData$provincie == "Vlaams Brabant", "Vlaams-Brabant",
    ifelse(pointsData$provincie == "Bruxelles", "HoofdstedelijkGewest", 
      ifelse(pointsData$provincie == "Li\u00E8ge", "Luik", 
        ifelse(pointsData$provincie == "Brabant Wallon", "Waals-Brabant",
          ifelse(pointsData$provincie == "Hainaut", "Henegouwen", pointsData$provincie)))))
  pointsData$nest_type <- "individual"
  pointsData$isBeheerd <- "untreated nest"
  
  ## Nest data
  nestenData$type <- "nest"
  currentYear <- as.numeric(format(Sys.Date(), "%Y"))
  nestenData$isBeheerd <- nestenData$geometry %in% nestenBeheerdData$geometry & nestenData$year == currentYear
  nestenData$isBeheerd <- ifelse(nestenData$isBeheerd, "managed nest", "untreated nest")
  
  keepColumns <- c("year", "type", "nest_type", "NAAM", "provincie", "GEWEST", "isBeheerd", "geometry")
  vespaBoth <- rbind(pointsData[, keepColumns], nestenData[, keepColumns])
  vespaBoth$nest_type[vespaBoth$nest_type %in% c("NA", "NULL")] <- NA 
  
  vespaBoth
  
}



#' Create summary data per region
#' @param data data.table with management data
#' @param shapeData list, each object is \code{SpatialPolygonsDataFrame}. 
#' Needed for the \code{regionLevel} specified
#' @param regionLevel character, should be one of 
#' \code{c("communes", "provinces", "gewest", "cell_code1", "cell_code10")}
#' @param year integer, year of interest
#' @param unit character, should be one of \code{c("cpue", "absolute")},
#' catch per unit of effort or absolute count
#' @param groupingVariable character, split the number of counts per group value
#' 
#' @return data.frame
#' 
#' @author mvarewyck
#' @importFrom dplyr filter group_by summarise 
#' @importFrom reshape2 dcast
#' @importFrom stats as.formula
#' @export
createSummaryRegions <- function(data, shapeData, 
  regionLevel = c("communes", "provinces", "gewest", "cell_code1", "cell_code10"),
  year = NULL, unit = c("absolute", "cpue", "difference"), groupingVariable = NULL) {
  
  # For R CMD check
  region <- NULL
  eventID <- NULL
  n_fuiken <- NULL
  count <- NULL
  effort <- NULL
  n <- NULL
  
  unit <- match.arg(unit)
  regionLevel <- match.arg(regionLevel)
  
  data <- as.data.frame(data)
  
  
  if (is.null(year)) {
    
    myYear <- unique(data$year)
    
  } else if (is.list(year)) { 
    
    # create periods
    data$year <- cut(data$year, 
      breaks = c(year[[1]][1], sapply(year, function(x) tail(x, n = 1))), 
      include.lowest = TRUE,
      labels = sapply(year, function(x) if (length(x) == 1) x else paste(x[1], "-", tail(x, n = 1)))
    )
    myYear <- levels(data$year)
    
  } else {
    
    myYear <- year  # rename for tidyverse filtering
    
  }
  
  
  regionVariable <- switch(regionLevel,
    communes = "NAAM",
    provinces = "provincie",
    gewest = "GEWEST",
    regionLevel
  )
  
  if (!regionVariable %in% colnames(data))
    return(NULL) else
    colnames(data)[colnames(data) == regionVariable] <- "region"
  
  if (is.null(data$count))
    data$count <- 1
  
  if (unit == "cpue") {
    
    summaryData <- data %>% 
      dplyr::filter(year %in% myYear, !is.na(region), region != "NA") %>% 
      dplyr::group_by(eventID, region, year) %>% 
      dplyr::summarise(effort = max(n_fuiken, na.rm = TRUE),
        n = sum(count, na.rm = TRUE)/effort) %>% 
      dplyr::group_by(region, year) %>% 
      dplyr::summarise(effort = sum(effort, na.rm = TRUE),
        n = sum(n, na.rm = TRUE)/effort)
    
    summaryData$outcome <- summaryData$n
    
  } else if (unit == "difference") {
    
    currentData <- data %>%
      dplyr::filter(year %in% myYear, !is.na(region), region != "NA") %>% 
      dplyr::group_by(region, year) %>% 
      dplyr::summarise(nCurrent = sum(count, na.rm = TRUE))
    previousData <- data %>%
      dplyr::filter(year %in% (myYear - 1), !is.na(region), region != "NA") %>% 
      dplyr::group_by(region, year) %>% 
      dplyr::summarise(nPrevious = sum(count, na.rm = TRUE))
    previousData$year <- previousData$year + 1
    summaryData <- merge(currentData, previousData)
    summaryData$n <- summaryData$nCurrent - summaryData$nPrevious
    
    summaryData$outcome <- ceiling(summaryData$n)
    
  } else {
    
    if (!is.null(groupingVariable)) {
      
      summaryData <- data %>%
        dplyr::filter(year %in% myYear, !is.na(region), region != "NA", region != "")
      
      if (nrow(summaryData) == 0)
        return(NULL)
      
      myFormula <- as.formula(paste("region + year ~", paste(groupingVariable, collapse = " + ")))
      summaryData <- reshape2::dcast(summaryData, myFormula, 
        value.var = "count", fun.aggregate = sum)
      
      summaryData$n <- apply(summaryData[, -(1:2), drop = FALSE], 1, sum, na.rm = TRUE)     
      
    } else {
      
      summaryData <- data %>%
        dplyr::filter(year %in% myYear, !is.na(region), region != "NA") %>% 
        dplyr::group_by(region, year) %>% 
        dplyr::summarise(n = sum(count, na.rm = TRUE))
      
    }
    
    summaryData$outcome <- ceiling(summaryData$n)
    
  }
  
  # Add names & times with 0 observations -> not for UTM
  if (regionLevel %in% c("gewest", "provinces", "communes")) {
    fullData <- cbind(expand.grid(
        year = myYear,
        region = if (regionLevel == "gewest")
            unique(shapeData$communes$GEWEST) else
            unique(shapeData[[regionLevel]]$NAAM)
      ))
    allData <- merge(summaryData, fullData, all.x = TRUE, all.y = TRUE)
    allData$outcome[is.na(allData$outcome)] <- 0
  } else allData <- summaryData

  
  attr(allData, "unit") <- unit
  
  # Create group variable
  allData <- createBinsData(data = allData,
    cutValues = cutBins(data = allData, nBins = 4))
  
  
  return(allData)
  
}


#' Map with occurrence and management for single species
#' @param managementData data.frame, management data; 
#' as returned by \code{\link{createSummaryRegions}}
#' @param occurrenceData data.frame, occurrence data
#' @param shapeData list with spatial data (grid and regions)
#' @inheritParams mapHeat
#' @param regionLevel character, region level to color polygons
#' @param palette character, color palette to be used, see also \code{\link[leaflet]{colorFactor}}
#' @param legend character, where to place legend
#' @param addGlobe boolean, whether to have background map
#' @return leaflet object
#' 
#' @author mvarewyck
#' @import leaflet
#' @export
mapRegions <- function(managementData, occurrenceData = NULL, shapeData, 
  baseMap = addBaseMap(),
  regionLevel = c("communes", "provinces"), palette = "YlOrBr",
  legend = "topright", addGlobe = FALSE) {
  
  spatialData <- shapeData[[regionLevel]]
  
  paletteFunction <- colorFactor(palette = palette, levels = levels(managementData$group), 
    na.color = "transparent",
    reverse = (palette != "YlOrBr"))
  valuesPalette <- managementData$group[match(spatialData$NAAM, managementData$region)]
  
  # Add borders
  if (regionLevel == "communes") {
    
    # TODO include in addBaseMap()
    myMap <- leaflet() %>% 
      addPolylines(
        data = shapeData$provinces, 
        weight = 3,
        color = "black",
        opacity = 0.8,
        group = "borderRegion"
      ) 
    
  } else if (regionLevel == "provinces") {
    
    myMap <- baseMap
    
  }
  
  
  myMap <- myMap %>% 
    addPolygons(
      data = spatialData,
      weight = 1,
      color = "gray",
      fillColor = ~ paletteFunction(valuesPalette),
      fillOpacity = 0.8,
      layerId = spatialData$NAAM,
      group = "region"
    )
  
  
  if (!is.null(occurrenceData)) {
    
    spread <- createCubeData(df = occurrenceData, shapeData = shapeData,
      groupVariable = "cell_code")
    myMap <- myMap %>%
      addPolylines(data = spread$cell_code1, 
        color = "blue",
        weight = 1) 
    
  }
  
  
  
  # Add legend
  if (legend != "none") { 
    
    myMap <- addLegend(
      map = myMap,
      position = legend,
      pal = paletteFunction, 
      values = valuesPalette,
      opacity = 0.8,
      title = translate("legend")$title,
      layerId = "legend"
    )
    
    if (!is.null(occurrenceData)) {
      pal <- function(x) return("blue")
      
      myMap <- leaflegend::addLegendFactor(
        map = myMap,
        position = legend,
        pal = pal,
        values = translate("occurrence")$title,
        opacity = 1,
        width = 15, height = 15,
        fillOpacity = 0,
        layerId = "legend2"
      ) 
    }
    
  }
  
  # Add background
  if (addGlobe) {
    
    myMap <- addProviderTiles(myMap, providers$Esri.WorldGrayCanvas)
    
  }
  
  myMap  
  
}


#' Map with management for single species
#' @inheritParams mapRegions 
#' @param report boolean whether the map is created for the report
#' @return ggplot object
#' 
#' @author mvarewyck
#' @import ggplot2
#' @importFrom ggspatial annotation_map_tile
#' @export
mapRegionsFacet <- function(managementData, shapeData,
  regionLevel = c("communes", "provinces", "cell_code1", "cell_code10"), 
  palette = "YlOrBr", legend = "right", addGlobe = FALSE, report = FALSE) {
  
  # For R CMD check
  group <- NULL
  
  subShape <- if (regionLevel %in% c("communes", "provinces"))
      shapeData[[regionLevel]] else
      shapeData[[paste0("utm", gsub("cell_code", "", regionLevel), "_bel_with_regions")]]
  
  plotData <- merge(subShape, managementData,
    by.x = if (regionLevel %in% c("communes", "provinces")) "NAAM" else "CELLCODE", 
    by.y = "region", 
    all.x = if (regionLevel %in% c("communes", "provinces")) TRUE else FALSE)
  
  if (nrow(plotData) == 0)
    return(NULL)
  
  paletteFunction <- colorFactor(palette = palette, levels = levels(plotData$group), 
    na.color = "transparent", reverse = (palette != "YlOrBr"))
  scaleValues <- paletteFunction(levels(plotData$group))
  names(scaleValues) <- levels(plotData$group)
  
  # Facet plot
  myPlot <- ggplot() + 
    geom_sf(data = plotData, aes(fill = group), size = ifelse(report, 0.15, 0.4), show.legend = TRUE) + 
    facet_wrap(~ year, ncol = 3) +
    scale_fill_manual(values = scaleValues, drop = FALSE) +
    theme_inbo(transparent = TRUE) + 
    theme(
      legend.position = legend,
      axis.text.x = element_blank(),
      axis.text.y = element_blank(),
      axis.ticks = element_blank()) +
    guides(fill = guide_legend(title = translate("legend")$title))
  
  if (addGlobe)
    # Add background globe
    myPlot <- myPlot + ggspatial::annotation_map_tile(
        zoom = 7, alpha = 0.5, forcedownload = FALSE,
        cachedir = system.file("extdata", package = "alienSpecies")) +
      # redraw polygons
      geom_sf(data = plotData, aes(fill = group), size = ifelse(report, 0.15, 0.4)) +
      labs(caption = "\u00a9 OpenStreetMap contributors")
  
  if (regionLevel == "communes") {
    # Add province borders
    myPlot <- myPlot +
      geom_sf(data = shapeData$provinces, fill = NA, color = "black", size = ifelse(report, 0.4, 0.8))
  } else if (regionLevel %in% c("cell_code1", "cell_code10")) {
    # Add gewest borders
    myPlot <- myPlot +
      geom_sf(data = shapeData$gewestbel, fill = NA, color = "black", size = ifelse(report, 0.4, 0.8))
  }
  
  myPlot
  
}


#' Create popup text to display in \code{\link{mapRegions}}
#' @param summaryData data.frame, as returned by \code{\link{createSummaryRegions}}
#' @inheritParams mapRegionsServer 
#' @inheritParams createSummaryRegions
#' @param showBron boolean whether to print info on bron
#' @return character vector with popup text for each row in \code{summaryData}
#' 
#' @author mvarewyck
#' @importFrom xtable xtable
#' @importFrom reshape2 melt dcast
#' @export
mapPopup <- function(summaryData, year, unit, showBron = FALSE) {
  
  
  paste0("<h4>", summaryData$region, "</h4>",
    "<strong>", translate("year")$title, "</strong>: ", year, "<br>",
    if (!is.null(unit)) 
      paste0("<strong>", translate(unit)$title, "</strong>: "), 
    if (showBron) {
        lapply(split(summaryData, summaryData$region), function(iData) {
            tmpData <- suppressWarnings(reshape2::melt(iData, id.vars = colnames(iData)[1:2]))
            tmpData$nest <- sapply(strsplit(as.character(tmpData$variable), split = "_"), function(x) x[1])
            tmpData$isBeheerd <- sapply(strsplit(as.character(tmpData$variable), split = "_"), function(x) x[2])

            tmpData <- tmpData[!is.na(tmpData$isBeheerd), ]
            formattedTable <- reshape2::dcast(tmpData[, c("nest", "isBeheerd", "value")], nest ~ isBeheerd, value.var = "value")
            formattedTable$nest[formattedTable$nest == "NA"] <- "unknown"
            formattedTable$nest <- translate(formattedTable$nest)$title
            formattedTable <- formattedTable[order(formattedTable$nest), ]
            colnames(formattedTable) <- translate(colnames(formattedTable))$title
            
            as.character(print(xtable::xtable(formattedTable), 
                include.rownames = FALSE, type = "html", print.results = FALSE))
          })
      } else {
        if (!is.null(unit) && unit == "cpue") 
          round(summaryData$effort, 2) else
          round(summaryData$n, 2)
      }
  )

}

#' Create labels for cutoff values
#' @param values numeric vector, cutoff values
#' @param newLabels character vector, current labels provided by the user;
#' default value is NULL
#' @return character vector, labels for the cutoff values
#' 
#' @author mvarewyck
#' @export
labelBins <- function(values, newLabels = NULL) {
  
  fromValues <- values[-length(values)] + c(0, rep(1, length(values)-2))
  toValues <- values[-1] 
  # Replace if 'from' larger than 'to'
  fromValues <- sapply(seq_along(fromValues), function(i) min(fromValues[i], toValues[i]))
  
  toReturn <- paste0(fromValues, "-", toValues)
  
  if (!is.null(newLabels)) {
    
    newLabels[is.na(newLabels)] <- toReturn[is.na(newLabels)]
    newLabels
    
  } else toReturn
  
}


#' Create cut-off values
#' @inheritParams createBinsData  
#' @param nBins integer, number of bins
#' @param binType character, type of bins; should be one of \code{c("userDefined", "quantiles", "uniform")}
#' @return numeric vector, cutoff values
#' 
#' @author mvarewyck
#' @export
cutBins <- function(data, nBins, binType = c("userDefined", "quantiles", "uniform")) {
  
  
  binType <- match.arg(binType)
  unit <- attr(data, "unit")
  
  if (unit == "cpue")
    responseVariable <- "effort" else
    responseVariable <- "n"
  
  uniqueResponses <- unique(data[[responseVariable]])
  uniqueResponses <- sort(uniqueResponses[!is.na(uniqueResponses)])  
  
  
  if (length(uniqueResponses) == nBins) {
    
    cutValues <- c(uniqueResponses, Inf)
    
  } else if (length(uniqueResponses) == (nBins+1)) {
    
    cutValues <- uniqueResponses
    
  } else if (binType == "quantiles") {
    
    cutValues <- round(quantile(data[[responseVariable]], probs = seq(0, 1, length.out = nBins+1), na.rm = TRUE))
    
  } else {
    
    dataRange <- range(data[[responseVariable]], na.rm = TRUE)
    cutValues <- round(dataRange[1] + c(0, (dataRange[2] - dataRange[1])/nBins*(1:nBins)))
    
  }
  
  for (i in seq_along(cutValues))
    if (duplicated(cutValues)[i])
      cutValues[i] <- cutValues[i-1] + 1
  
  cutValues
  
}


#' Create bins data
#' @param data data.frame, as returned by \code{\link{createSummaryRegions}} 
#' @param cutValues numeric vector, if \code{binType} is "userDefined" this can
#' contain the cut values defined by the user; default is NULL
#' @param customLabels character vector, labels that should be used for the groups;
#' if NULL the code will generate some labels; default is NULL
#' @return data.frame as in \code{data} but with additional column "group"
#' 
#' @author mvarewyck
#' @importFrom stats quantile
#' @export
createBinsData <- function(data, cutValues, customLabels = NULL) {
  
  newLabels <- labelBins(cutValues, newLabels = customLabels)
  breakValues <- cutValues
  breakValues[length(breakValues)] <- Inf
  
  unit <- attr(data, "unit")
  
  if (unit == "cpue")
    responseVariable <- "effort" else
    responseVariable <- "n"
  
  data$group <- cut(
    x = data[[responseVariable]], 
    breaks = breakValues, 
    include.lowest = TRUE,
    labels = newLabels)
  
  
  data
  
}



#' Create user input for defining cutoff bins - server side
#' @inheritParams mapRegionsUI
#' @return ui object
#' 
#' @author mvarewyck
#' @export
createBinsUI <- function(id) {
  
  ns <- NS(id)
  
  fixedRow(
    column(4, 
      uiOutput(ns("nBinsOut")),
      selectInput(inputId = ns("binType"), label = "binType", 
        choices = c("userDefined", "uniform", "quantiles")),
      fluidRow(
        column(6, uiOutput(ns("binNames"))),
        column(6, uiOutput(ns("binBreaks")))
      )
    ),
    column(6, 
      plotOutput(ns("binDescriptives"))
    )
  )
  
}


#' Create user input for defining cutoff bins - server side
#' @inheritParams mapRegionsServer
#' @param data reactive data.frame; see also \code{createBins}
#' @return reactive data.frame, binned data
#' 
#' @author mvarewyck
#' @importFrom graphics barplot text
#' @export
createBinsServer <- function(id, data) {
  
  moduleServer(id,
    function(input, output, session) {
      
      ns <- session$ns
      
      previousType <- reactiveVal("userDefined")
      previousBins <- reactiveVal(4)
      
      observe({
          
          updateSliderInput(session, inputId = "nBins",
            label = translate("nBins")$title)
          
        })
      
      observe({
          
          binTypes <- c("userDefined", "uniform", "quantiles")
          names(binTypes) <- translate(binTypes)$title
          
          updateSelectInput(session, inputId = "binType",
            label = translate("binType")$title, 
            choices = binTypes)
          
        }) 
      
      lowestValue <- reactive({
          
          unit <- attr(data(), "unit")
          
          if (unit == "cpue")
            responseVariable <- "effort" else
            responseVariable <- "n"
          
          min(c(0, data()[[responseVariable]]), na.rm = TRUE)
          
        })
      
      output$nBinsOut <- renderUI({
          
          req(data())
          
          unit <- attr(data(), "unit")
          
          if (unit == "cpue")
            responseVariable <- "effort" else
            responseVariable <- "n"
          
          possibleValues <- unique(data()[[responseVariable]])
          maxBins <- length(possibleValues[!is.na(possibleValues)]) - 1
          previousBins(min(4, maxBins))
          
          sliderInput(inputId = ns("nBins"), label = "nBins", 
            min = if (maxBins <= 5) 0 else 3, 
            max = min(8, maxBins), 
            value = min(4, maxBins),
            step = 1)
          
        })
      
      colorBins <- reactive({
          
          req(input$nBins)
          
          palette <- if (attr(data(), "unit") == "difference") "RdYlGn" else "YlOrBr"
          paletteFunction <- colorFactor(palette = palette, levels = letters[1:input$nBins], 
            na.color = "transparent", reverse = (palette != "YlOrBr"))
          
          paletteFunction(letters[1:input$nBins])
          
        })
      
      originalBreaks <- reactive({
          
          cutBins(
            data = data(), 
            nBins = req(input$nBins), 
            binType = req(input$binType)
          )
          
        })
      
      output$binNames <- renderUI({
          
          req(input$nBins)
          
          currentGroups <- labelBins(
            values = originalBreaks()
          )
          
          lapply(1:input$nBins, function(i) {
              
              tagList(
                textInput(ns(paste0("classLabel", i)), 
                  label = if (i == 1) translate("name")$title else "", 
                  value = currentGroups[i]),
                tags$style(paste0("#", ns(paste0("classLabel", i)), 
                    " {background-color: ", colorBins()[i], 
                    if (i > ceiling(input$nBins/2)) "; color: white", ";}"))
              )
              
            })
          
        })
      
      output$binBreaks <- renderUI({
          
          req(input$binType)
          req(input$nBins)
          
          if (input$binType == "userDefined") {
            
            lapply(1:input$nBins, function(i) {
                
                if (i != input$nBins) numericInput(ns(paste0("classBound", i)), 
                    label = if (i == 1) translate("break")$title else "",
                    value = originalBreaks()[i])
                
              })
            
          } else {
            
            lapply(1:input$nBins, function(i) {
                
                if (i != input$nBins) shinyjs::disabled(numericInput(ns(paste0("classBound", i)), 
                      label = if (i == 1) translate("break")$title else "",
                      value = originalBreaks()[i]))
                
              })
            
          }
          
        })
      
      adjustedBreaks <- reactive({
          
          req(input$nBins)
          req(input$binType)
          
          if (input$binType == "userDefined") {
            c(lowestValue(), 
              sapply(1:input$nBins, function(i) 
                  if (i == input$nBins)
                    Inf else 
                    req(input[[paste0("classBound", i)]]))) 
          } else {
            originalBreaks()
          }
        
        })
      
      binnedDataAfter <- reactive({
          
          createBinsData(
            data = data(),
            cutValues = adjustedBreaks(),
            customLabels = sapply(1:input$nBins, function(i) input[[paste0("classLabel", i)]])
          )
        
        })
      
      output$binDescriptives <- renderPlot({
          
          validate(need(class(tryCatch(binnedDataAfter(), 
                  error = function(err) err$message)) == "data.frame",
              translate("noData")$title))
          
          classTable <- table(binnedDataAfter()$group)
          originalLabels <- paste0("(", labelBins(values = adjustedBreaks()), ")")
          
          bp <- barplot(classTable, las = 1, ylab = translate("number")$title,
            col = colorBins())
          text(x = bp[,1], y = -max(classTable)/5, adj = c(0.5, 0), originalLabels, offset = 3, cex = 0.8, xpd = TRUE)
          
        })
      
      return(binnedDataAfter)
    
    })
  
}



#' Shiny module for creating the plot \code{\link{mapCube}} - server side
#' 
#' @inheritParams welcomeSectionServer
#' @inheritParams createCubeData
#' @inheritParams mapCubeServer
#' @inheritParams mapCubeUI
#' @inheritParams createSummaryRegions
#' @param regionLevels character vector, lists options for regionlevel
#' choices
#' @param df reactive data.frame, data as loaded by \code{\link{loadGbif}}
#' @param occurrenceData data.table, as obtained by \code{loadTabularData(type = "occurrence")}
#' @param filter reactive list with filters to be shown in the app;
#' values define the choices in \code{selectInput}
#' @param facet boolean, if TRUE a static facet plot is created; if FALSE an
#' interactive leaflet map is created
#' 
#' @return no return value
#' 
#' @author mvarewyck
#' @import shiny
#' @import leaflet
#' @importFrom htmlwidgets saveWidget
#' @importFrom webshot2 webshot
#' @importFrom sf st_drop_geometry
#' @importFrom ggplot2 ggsave
#' @export
mapRegionsServer <- function(id, species, gewest, df, occurrenceData, shapeData,
  regionLevels = c("communes", "provinces"), filter = reactive(NULL), 
  facet = FALSE, dashReport = NULL, triggerReport = reactive(NULL)) {
  
  moduleServer(id,
    function(input, output, session) {
      
      # For R CMD check
      year <- NULL
      currentYear <- as.numeric(format(Sys.Date(), "%Y")) - 1
      
      ns <- session$ns
      htmlFile <- tempfile(fileext = ".html")
      pngFile <- tempfile(fileext = ".png")
      
      results <- reactiveValues()
      
      noData <- reactive(translate("noData"))
      tmpTranslation <- reactive(translate(
          if (!facet)
              "management-mapOccurrence" else
              "management-mapInvasion"))
      
      title <- reactive({
          
          decodeText(text = tmpTranslation()$title, 
            params = c(
              list(species = species()), 
              if (!is.null(input$year)) 
                list(period = if (!is.null(input$period))
                      c(input$period, input$year) else
                      input$year
                ))
          )
          
        })
      
      output$titleMapRegions <- renderUI({
        h3(
          actionLink(
            inputId = ns("toggleMapRegions"),
            label = HTML(title())
          )
        )
      })
      
      observeEvent(input$toggleMapRegions, {
        shinyjs::toggle(id = "mapRegionsBody", anim = TRUE)
      })
      
      output$descriptionMapRegions <- renderUI(HTML(tmpTranslation()$description))
      
      
      # Filters
      output$year <- renderUI({
          
          req(df())
          
          choices <- range(df()$year, na.rm = TRUE)
          
          div(class = "sliderBlank",
            sliderInput(
              inputId = ns("year"), 
              label = paste0(
                translate("year")$title,
                if (!facet)
                  paste0(" (", translate("map")$title, ")")),
              min = choices[1],
              max = choices[2],
              value = currentYear,
              step = 1,
              sep = "", 
              width = "100%"
            )
          )
          
        })
      
      output$period <- renderUI({
          
          req(nrow(df()) > 0)
          
          # initialize
          if (is.null(results$period_value))
            results$period_value <- range(df()$year, na.rm = TRUE)
          
          sliderInput(inputId = ns("period"), 
            label = paste0(
              translate("period")$title,
              " (", translate("graph")$title, ")"),
            value = results$period_value,
            min = min(df()$year, na.rm = TRUE),
            max = max(df()$year, na.rm = TRUE),
            step = 1,
            sep = "")
          
        })
      
      ## Periode (grafiek)
      # freeze value - when input$regionLevel changes
      observeEvent(input$regionLevel, {
          
          if (is.null(input$period)) {
            results$period_value <- range(df()$year, na.rm = TRUE)
          } else {
            results$period_value <- input$period
          }
          
        })
      
      output$unit <- renderUI({
          
          choices <- c("absolute", "difference", "cpue")
          names(choices) <- translate(choices)$title
          
          selectInput(inputId = ns("unit"), label = translate("unit")$title, 
            choices = choices)
          
        })
      
      output$filters <- renderUI({
          
          if (!is.null(filter()))
            fixedRow(lapply(names(filter()), function(filterName) {
                
                choices <- filter()[[filterName]]
                names(choices) <- translate(choices)$title
                
                column(6, 
                  selectInput(inputId = ns(filterName), 
                    label = translate(filterName)$title,
                    choices = choices,
                    multiple = TRUE, selected = filter()[[filterName]])
                )
              }))
          
        })
      
      subShape <- reactive({
          
          req(gewest())
          # Subset for GEWEST
          lapply(shapeData, function(iData) {
              if ("GEWEST" %in% colnames(iData)){
                iData$GEWEST <- dplyr::recode(iData$GEWEST, "Brussels" = "brussels", "Vlaams"="flanders", "Waals" =  "wallonia")
                iData[iData$GEWEST %in% gewest(), ]
              }else{
                iData[apply(sf::st_drop_geometry(iData[, paste0("is", simpleCap(gewest())), drop = FALSE]), 1, sum) > 0, ]
              }
            })
          
        })
      
      output$regionLevel <- renderUI({
          
          choices <- regionLevels
          names(choices) <- translate(choices)$title
          
          selectInput(inputId = ns("regionLevel"), label = translate("regionLevel")$title,
            choices = choices)
          
        })
      
      output$region <- renderUI({
          
          choices <- sort(unique(subShape()[[req(input$regionLevel)]]$NAAM))
          # expected to be missing for some region levels
          names(choices) <- suppressWarnings(translate(choices)$title)
          
          selectInput(inputId = ns("region"), label = translate("regions")$title,
            choices = choices, multiple = TRUE)
          
        })
      
      # Map attributes
      output$legend <- renderUI({
          
          legendChoices <- if (facet)
              c("bottom", "top", "right", "left", "none") else
              c("topright", "bottomright", "topleft", "bottomleft", "none")
          names(legendChoices) <- sapply(legendChoices, function(x) translate(x)$title)
          
          selectInput(inputId = ns("legend"), 
            label = translate("legend")$title,
            choices = legendChoices)
          
        })
      
      
      # Subset on filters
      subData <- reactive({
          
          req(inherits(df(), "data.frame"))
          
          filterData <- df()
          
          # Other filters
          if (!is.null(filter()))
            for (iFilter in names(filter())) {
              if (!is.null(input[[iFilter]]))
                filterData <- filterData[filterData[[iFilter]] %in% input[[iFilter]], ]
            }
          
          filterData
          
        })
           
      binnedData <- reactiveVal()
      
      summaryData <- reactive({
          
          req(nrow(subData()) > 0)
          
          selectedYear <- if (is.null(input$year))
              currentYear else 
              input$year
          
          toReturn <- createSummaryRegions(data = subData(), 
            shapeData = shapeData,
            regionLevel = if (is.null(input$regionLevel)) "communes" else input$regionLevel,
            year = if (facet)
                list(
                  c(selectedYear-8, selectedYear-5), 
                  c(selectedYear-4, selectedYear-1),
                  selectedYear) else
                selectedYear, 
            unit = if (is.null(input$unit)) "absolute" else input$unit,
            groupingVariable = if (!is.null(filter())) c("nest_type", "isBeheerd")
          )
          
          isolate(binnedData(toReturn))
          
          toReturn
          
        })
      
      
      observe({
          
          updateActionButton(session, inputId = "binConfirm",
            label = translate("binConfirm")$title)
          
        })
      
      observe({
          
          results$tmpBinnedData <- createBinsServer(id = "mapRegions",
            data = summaryData)
          
        })
      
      observeEvent(input$binConfirm, {

          isolate(binnedData(results$tmpBinnedData()))
          
        })
      
      # Filter Occurrence data
      subOccurrence <- reactive({
          
          selectedYear <- if (is.null(input$year))
              currentYear else 
              input$year
          
          # Filter on taxonKey and year
          occurrenceData[
            occurrenceData$scientificName == species() & 
              occurrenceData$year == selectedYear, ]
          
        })
      
      
      # Send map to the UI
      output$regionsPlot <- renderLeaflet({
          
          req(!facet)
          validate(need(nrow(req(summaryData())) > 0, noData()),
            need(nrow(req(binnedData())) > 0, noData()))
          
          mapRegions(
            managementData = binnedData(),
            occurrenceData = subOccurrence(),
            shapeData = subShape(),
            regionLevel = input$regionLevel,
            baseMap = addBaseMap(regions = gewest()),
            addGlobe = isolate(input$globe),
            palette = if (!is.null(input$unit) && input$unit == "difference") "RdYlGn" else "YlOrBr"
          ) %>%
          leaflet.extras::addFullscreenControl()
          
        })
      
      output$regionsPlotFacet <- renderPlot({
          
          req(facet)
          validate(need(nrow(req(summaryData())) > 0, noData()),
            need(nrow(req(binnedData())) > 0, noData()))

          mapRegionsFacet(
            managementData = binnedData(),
            shapeData = subShape(),
            regionLevel = req(input$regionLevel),
            legend = input$legend,
            addGlobe = input$globe,
            palette = if (!is.null(input$unit) && input$unit == "difference") "RdYlGn" else "YlOrBr"
          )
          
        })
      
      # Shape data for regionLevel
      spatialData <- reactive({
          
          shapeData[[req(input$regionLevel)]]
          
        })
      
      # Define text to be shown in the pop-ups
      textPopup <- reactive({
          
          validate(need(nrow(req(binnedData())) > 0, noData()))
          
          mapPopup(summaryData = binnedData(), year = input$year,
            unit = input$unit, showBron = !is.null(filter()))
          
        })
      
      # Add popups
      observe({
          
          validate(need(textPopup(), noData()))
          
          currentMap <- leafletProxy("regionsPlot") 
          currentMap %>% clearPopups()
          
          event <- input$regionsPlot_shape_click
          
          if (!is.null(event)) {
            
            if (!is.null(event$id)) {
              
              if (event$id %in% binnedData()$region) {
                
                textSelected <- textPopup()[
                  binnedData()$region == event$id]
                
                isolate({
                    
                    currentMap %>% 
                      addPopups(event$lng, event$lat, popup = textSelected)
                    
                  }) 
                
              }
              
            }
            
          }
          
        })
      
      # Add world map
      observe({
          
          proxy <- leafletProxy("regionsPlot")
          
          if (!is.null(input$globe) & !is.null(proxy)){
            
            if (input$globe) {
              
              proxy %>% addProviderTiles(providers$Esri.WorldGrayCanvas)
              
            } else {
              
              proxy %>% clearTiles()
              
            }
            
          }
          
        })
      
      # Add legend
      observe({
          
          req(input$legend)
          req(!facet)
          req(binnedData())
          
          proxy <- leafletProxy("regionsPlot")
          proxy %>% 
            removeControl(layerId = "legend") %>% 
            removeControl(layerId = "legend2")
          
          if (input$legend != "none") {
            
            palette <- if (!is.null(input$unit) && input$unit == "difference") "RdYlGn" else "YlOrBr"
            paletteFunction <- colorFactor(palette = palette, levels = levels(binnedData()$group), 
              na.color = "transparent", reverse = (palette != "YlOrBr"))
            valuesPalette <- binnedData()$group[match(spatialData()$NAAM, binnedData()$region)]
            
            
            proxy %>% addLegend(
              position = input$legend,
              pal = paletteFunction, 
              values = valuesPalette,
              opacity = 0.8,
              title = translate("legend")$title,
              layerId = "legend"
            )
            
            if (!is.null(occurrenceData)) {
              pal <- function(x) return("blue")
              
              proxy %>% leaflegend::addLegendFactor(
                position = input$legend,
                pal = pal,
                values = translate("occurrence")$title,
                opacity = 1,
                fillOpacity = 0,
                width = 15, height = 15,
                layerId = "legend2"
              )
            }
            
          }
          
        })
      
      # Which region(s) are selected?
      observe({
          
          event <- input$regionsPlot_shape_click
          
          if (!is.null(event)) {
            
            if (!is.null(event$id)) {
              
              currentSelected <- isolate(input$region)
              
              if (event$id %in% currentSelected) {
                # Remove from list
                
                updateSelectInput(session, inputId = "region", 
                  selected = currentSelected[- which(currentSelected == event$id)])
                
                
              } else {
                # Add to list
                
                updateSelectInput(session, inputId = "region", 
                  selected = c(currentSelected, event$id))
                
              }
              
            }
            
          }
          
        })
      
      # Plot thick border for selected regions
      observe({
          
          if (length(input$region) > 0) {
            
            leafletProxy("regionsPlot") %>%
              clearGroup(group = "regionLines") %>%
              addPolylines(
                data = subset(spatialData(), spatialData()$NAAM %in% input$region), 
                color = "gray", weight = 5,
                group = "regionLines")
            
          } else {
            
            leafletProxy("regionsPlot") %>%
              clearGroup(group = "regionLines")
            
          }
          
        })
      
      # Create final map (for download)
      finalMap <- reactive({
          
          req(nrow(summaryData()) > 0)
          
          if (facet) {
            
            myPlot <- mapRegionsFacet(
              managementData = binnedData(),
              shapeData = subShape(),
              regionLevel = if (is.null(input$regionLevel)) "communes" else input$regionLevel,
              legend = if (is.null(input$legend)) "bottom" else input$legend,
              addGlobe = if (is.null(input$globe)) FALSE else input$globe,
              palette = if (!is.null(input$unit) && input$unit == "difference") "RdYlGn" else "YlOrBr",
              report = TRUE
            )
            
            ggplot2::ggsave(pngFile, plot = myPlot, width = 8, height = 4, dpi = 150)
            pngFile
            
          } else {
            
            newMap <- mapRegions(
              managementData = binnedData(), 
              occurrenceData = subOccurrence(), 
              shapeData = subShape(), 
              baseMap = addBaseMap(regions = gewest()),
              regionLevel = if (is.null(input$regionLevel)) "communes" else input$regionLevel,
              legend = if (is.null(input$legend)) "topright" else input$legend, 
              addGlobe = if (is.null(input$globe)) FALSE else input$globe,
              palette = if (!is.null(input$unit) && input$unit == "difference") "RdYlGn" else "YlOrBr")
            
            
            # save the zoom level and centering to the map object
            if (!is.null(input$regionsPlot_center))
              newMap <- newMap %>% setView(
                lng = input$regionsPlot_center$lng,
                lat = input$regionsPlot_center$lat,
                zoom = input$regionsPlot_zoom
              )
            
            # write map to temp .html file
            req(newMap)
            htmlwidgets::saveWidget(newMap, file = htmlFile, selfcontained = FALSE)
            
            # output is path to temp .html file containing map
            htmlFile
            
          }
          
        }) 
      
        # Download the map
      output$downloadMapButton <- renderUI({
          if (facet) {
            downloadButton(ns("download_facet"), 
              label = translate("downloadMap")$title, 
              class = "downloadButton")
          } else {
          downloadButton(ns("download"), 
            label = translate("downloadMap")$title, 
            class = "downloadButton")
#            actionButton(ns("download"), 
#              label = translate("downloadMap")$title, 
#              icon = icon("download"),
#              class = "btn-default shiny-download-link downloadButton", type = "button")
          }
        })
      
      output$download_facet <- downloadHandler(
        filename = function()
          nameFile(species = species(),
            period = input$year, 
            content = "management", fileExt = "png"),
        content = function(file) {
          file.copy(from = finalMap(), to = file, overwrite = TRUE)
          
        }
      )
        
#      observeEvent(input$download, {
#          leafletProxy("regionsPlot") %>% leaflet.extras2::easyprintMap(
#            sizeModes = "CurrentSize",
#            filename = nameFile(species = species(),
#              period = input$year, 
#              content = "management", fileExt = "png")
#          )
#          
#        })

      output$download <- downloadHandler(
        filename = function()
          nameFile(species = species(),
            period = input$year, 
            content = "management", fileExt = "png"),
        content = function(file) {
          
          # convert temp .html file into .png for download
          webshot2::webshot(url = finalMap(), file = file,
            vwidth = 1200, vheight = 600, cliprect = "viewport")
          
        }
      )
      
      output$downloadData <- downloadHandler(
        filename = function()
          nameFile(species = species(),
            period = input$year, 
            content = if (!facet) "management_data" else "invasion_data", 
            fileExt = "csv"),
        content = function(file) {
          
          ## write data to exported file
          write.table(x = binnedData(), file = file, quote = FALSE, row.names = FALSE,
            sep = ";", dec = ",")
          
        })
      
      
      
      ## Time plot for Flanders (reference) ##
      ## ---------------------------------- ##
      
      timeDataFlanders <- reactive({
          
          req(input$period)
          
          createSummaryRegions(
            data = subData(), 
            shapeData = shapeData,
            regionLevel = "gewest",
            year = input$period[1]:input$period[2],
            unit = input$unit
          )
          
        })
      
      plotFlanders <- plotModuleServer(id = "timePlotFlanders",
        plotFunction = "trendYearRegion", 
        data = reactive({
            timeDataFlanders()[timeDataFlanders()$region %in% req(gewest()), ]
          }),
        period = reactive(input$period)
      )
      
      
      
      ## Time plot for selected region ##
      ## ----------------------------- ##
      
      observeEvent(input$regionLevel, {
          
          updateCheckboxInput(session = session, inputId = "combine",
            label = paste(translate("combineRegions")$title, 
              translate(input$regionLevel)$title))
          
        })  
      
      # Create data for map, time plot
      timeData <- reactive({
          
          req(input$period)
          
          createSummaryRegions(
            data = subData(),
            shapeData = shapeData,
            regionLevel = req(input$regionLevel),
            year = input$period[1]:input$period[2],
            unit = input$unit
          )
          
        })
      
      plotRegion <- plotModuleServer(id = "timePlot",
        plotFunction = "trendYearRegion", 
        data = reactive({
            timeData()[timeData()$region %in% req(input$region), ]
          }),
        period = reactive(input$period),
        combine = reactive(input$combine)
      )
      
      
      ## Report Objects ##
      ## -------------- ##
      
      observeEvent(triggerReport(), {
          
          # Return the static values
          dashReport[[if (!facet)
                ns("mapOccurrence") else
                ns("mapInvasion")]] <- c(
              list(
                plot = isolate(finalMap()),
                title = isolate(title()),
                description = isolate(tmpTranslation()$description)
              ),
              if (!inherits(try(plotFlanders(), silent = TRUE), "try-error"))
                list(
                  plotFlanders = isolate(plotFlanders()$plot)
                ),
              if (!inherits(try(plotRegion(), silent = TRUE), "try-error"))
                list(
                  plotRegion = isolate(plotRegion()$plot)
                ),
              reactiveValuesToList(input)
            )
          
        })
      
      
      return(dashReport)
      
    })  
} 



#' Shiny module for creating the plot \code{\link{mapCube}} - UI side
#' @inheritParams welcomeSectionServer
#' @param plotDetails character vector, which plots to be shown below the map
#' @param showUnit boolean, whether to show the option to choose unit;
#' default is TRUE
#' @inheritParams mapRegionsServer
#' @return UI object
#' 
#' @author mvarewyck
#' @import shiny
#' @importFrom leaflet leafletOutput
#' @export
mapRegionsUI <- function(id, plotDetails = NULL, showUnit = TRUE, facet = FALSE) {
  
  ns <- NS(id)
  
  # Occurrence Map
  tags$div(class = "container",
           
           uiOutput(ns("titleMapRegions")),
           
           tags$div(
             id = ns("mapRegionsBody"),
             
             uiOutput(ns("descriptionMapRegions")),
             
             wellPanel(
               fixedRow(
                 column(6, uiOutput(ns("regionLevel"))),
                 if (!facet)
                   column(6, uiOutput(ns("region"))),
                 column(6, uiOutput(ns("year"))),
                 if (!facet)
                   column(6, uiOutput(ns("period")))
               ),
               uiOutput(ns("filters")),
               fixedRow(
                 column(6, uiOutput(ns("legend"))),
                 if (showUnit)
                   column(6, uiOutput(ns("unit")))
               ),
               if ("region" %in% plotDetails)
                 checkboxInput(inputId = ns("combine"), 
                               label = "Combine all selected regions"),
               checkboxInput(inputId = ns("globe"), label = "Show globe"),
               
               actionLink(ns("showClasses"), label = "Edit classes", 
                          icon = icon("angle-double-down", class = "green-icon")),
               
               conditionalPanel("input.showClasses % 2 == 1", ns = ns,
                                createBinsUI(id = ns("mapRegions")),
                                actionButton(inputId = ns("binConfirm"), label = "binConfirm")
               )
             ),
             
             if (!facet)
               withSpinner(leafletOutput(ns("regionsPlot"), height = "600px")) else
                 withSpinner(plotOutput(ns("regionsPlotFacet"))),
             
             tags$br(),
             
             tags$div(uiOutput(ns("downloadMapButton")), style = "display:inline-block;"),
             downloadButton(ns("downloadData"), label = "Download data", class = "downloadButton"),
             
             fixedRow(
               if ("flanders" %in% plotDetails) 
                 column(6,
                        plotModuleUI(id = ns("timePlotFlanders"), height = "400px"),
                        optionsModuleUI(id = ns("timePlotFlanders"), exportData = TRUE,
                                        doWellPanel = FALSE)
                 ),
               if ("region" %in% plotDetails)
                 column(6,
                        plotModuleUI(id = ns("timePlot"), height = "400px"),
                        optionsModuleUI(id = ns("timePlot"), exportData = TRUE,
                                        doWellPanel = FALSE)
                 )
             ),
             
             tags$hr()
           )
  )
}
