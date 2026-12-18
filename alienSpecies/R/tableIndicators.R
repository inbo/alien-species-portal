#' Create table for display in the app
#' 
#' @param exotenData data.frame, as read from \code{\link{loadTabularData}}
#' @param unionlistData data.frame, as read from \code{\link{loadTabularData}}
#' @param occurrenceData data.frame, as read from \code{\link{loadTabularData}}
#' @param subcatLabel character, translated label for the subcategories toggle
#' @return data.frame
#' 
#' @author mvarewyck
#' @importFrom stats aggregate
#' @export
tableIndicators <- function(exotenData, unionlistData, occurrenceData, subcatLabel = "Subcategories") {
  
  # For R CMD check
  pathway <- NULL
  pathway_full <- NULL
  first_observed <- NULL
  
  if (nrow(exotenData) == 0)
    return(NULL)
  
  tableData <- exotenData[, c("key", "nubKey", "species", "vernacular_name_col", 
                              "gbifLink", "first_observed", "last_observed", "habitat",
                              "pathway_level1", "pathway_level2", "degree_of_establishment", "sourceLink", "locality")]
  
  ## Format pathways: show main category (pathway_level1) cleanly,
  ## with full category + subcategory (pathway_level2) inside a compact toggle
  tableData[, pathway_full := ifelse(
    is.na(pathway_level1) & is.na(pathway_level2),
    NA_character_,
    ifelse(
      is.na(pathway_level2) | pathway_level2 == "",
      paste0("<strong>", pathway_level1, "</strong>"),
      paste0("<strong>", pathway_level1, ":</strong> ", pathway_level2)
    )
  )]
  
  if (all(is.na(tableData$pathway_level1)) && all(is.na(tableData$pathway_full))) {
    pathwaySummary <- data.frame(key = unique(tableData$key), pathway = NA_character_, stringsAsFactors = FALSE)
  } else {
    pw1 <- aggregate(pathway_level1 ~ key, data = tableData, na.action = na.pass, FUN = function(x) {
      vals <- unique(x[!is.na(x) & x != ""])
      if (length(vals) == 0) NA_character_ else paste(vals, collapse = "</br>")
    })
    pwFull <- aggregate(pathway_full ~ key, data = tableData, na.action = na.pass, FUN = function(x) {
      vals <- unique(x[!is.na(x) & x != ""])
      if (length(vals) == 0) NA_character_ else paste(vals, collapse = "</br>")
    })
    pathwaySummary <- merge(pw1, pwFull, by = "key", all = TRUE)
    pathwaySummary <- pathwaySummary[!duplicated(pathwaySummary$key), ]
    
    pathwaySummary$pathway <- ifelse(
      is.na(pathwaySummary$pathway_level1) | pathwaySummary$pathway_level1 == "",
      NA_character_,
      paste0(
        '<div class="pathway-cell-summary">', pathwaySummary$pathway_level1, '</div>',
        '<details class="pathway-cell-details" onclick="event.stopPropagation();">',
        '<summary onclick="event.stopPropagation();">', subcatLabel, '</summary>',
        '<div class="pathway-cell-full" onclick="event.stopPropagation();">', pathwaySummary$pathway_full, '</div>',
        '</details>'
      )
    )
    pathwaySummary <- pathwaySummary[, c("key", "pathway")]
  }
  
  # combine locality & first_observed
  tableData[, first_observed := do.call(paste, c(.SD, sep = ": ")), .SDcols = c("locality", "first_observed")]
  
  # remove redundant variables
  tableData[, c("locality", "pathway_level1", "pathway_level2", "pathway_full") := NULL]
  
  # combine multiple rows
  combinedData <- sapply(c("first_observed", "degree_of_establishment"), function(iName) {
    if (all(is.na(tableData[[iName]]))) {
      newData <- data.frame(key = unique(tableData$key), iName = NA)
    } else {
      newData <- aggregate(base::get(iName) ~ key, data = tableData, FUN = function(x)
        paste(unique(x), collapse = "</br>"))
    }
    colnames(newData)[2] <- iName
    newData[!duplicated(newData$key), ]
  }, simplify = FALSE)
  
  # Keep unique keys
  tableData <- tableData[!duplicated(tableData$key), ]
  for (iName in names(combinedData)) {
    tableData[, iName] <- NULL
    tableData <- merge(tableData, combinedData[[iName]], by = "key", all.x = TRUE)
  }
  tableData <- merge(tableData, pathwaySummary, by = "key", all.x = TRUE)
  
  expectedFiles <- gsub(" ", "_", tableData$species)
  availableFiles <- aws.s3::get_bucket_df(
    bucket = config::get("bucket", file = system.file("config.yml", package = "alienSpecies")))$Key
  
  colorCode <- sapply(expectedFiles, function(iSpecies) if (any(grepl(iSpecies, availableFiles)))
    "green" else "black")
  # Add unionlist info
  tableData$unionColor <- ifelse(tableData$nubKey %in% unionlistData$taxonKey, colorCode, NA)
  # Add occurrence info
  tableData$occurColor <- ifelse(tableData$nubKey %in% occurrenceData$taxonKey, colorCode, NA)
  
  # Remove after matching
  tableData$nubKey <- NULL
  
  tableData[order(tableData$species), c("key", "species", "vernacular_name_col", 
                                        "gbifLink", "habitat", "first_observed", "last_observed", "degree_of_establishment", 
                                        "pathway", "sourceLink", "unionColor", "occurColor")] 
  
}




#' Shiny module for creating the table \code{\link{tableIndicators}} - server side
#' @inheritParams welcomeSectionServer
#' @inheritParams tableIndicators
#' @return no return value
#' 
#' @author mvarewyck
#' @import shiny
#' @import leaflet
#' @importFrom htmlwidgets saveWidget
#' @importFrom DT renderDT datatable
#' @export
tableIndicatorsServer <- function(id, exotenData, unionlistData, occurrenceData) {
  
  moduleServer(id,
               function(input, output, session) {
                 
                 ns <- session$ns
                 selectedKey <- reactiveVal()
                 
                 
                 
                 ### Table overview
                 ### -----------------
                 
                 output$tableOverviewLink <- renderUI({
                   
                   actionLink(inputId = ns("tableShowOverview"), 
                              label = translate("tableTitle")$title, 
                              icon = icon("angle-double-down", class = "green-icon"))
                   
                 })
                 
                 output$tableOverviewText <- renderUI({
                   tagList(
                     tags$em(HTML(translate("tableIndicators")$description)),
                     div(style = "margin-left: 20px;",
                         p(style = "margin: 2px 0;",icon("star"), tags$em(HTML(translate("is_union")$title))),
                         p(style = "margin: 2px 0;",icon("play"), tags$em(HTML(translate("min_1_obs")$title)))
                     ),
                     tags$em(HTML(translate("colors_text")$title)),
                     div(style = "margin-left: 20px;",
                         p(style = "margin: 2px 0;",drawBullet(color = "black"), tags$em(HTML(translate("only_obs")$title))),
                         p(style = "margin: 2px 0;",drawBullet(color = "#E4E517"), tags$em(HTML(translate("all_out")$title)))
                     )
                   )
                 })
                 
                 ### Table Output
                 ### -----------------
                 
                 output$table <- renderDT({
                   
                   validate(need(nrow(exotenData()) > 0, "No data available"))
                   
                   subcatLabel <- translate("subcategories")$title
                   if (is.null(subcatLabel) || !nzchar(subcatLabel)) {
                     subcatLabel <- "Subcategories"
                   }
                   
                   tableData <- tableIndicators(exotenData = exotenData(),
                                                unionlistData = unionlistData,
                                                occurrenceData = occurrenceData,
                                                subcatLabel = subcatLabel)
                   
                   # More column
                   tableData$more <- paste0('
              <div class="btn-group" style="display:inline-flex" role="group">
              ',
                                            # Button to union
                                            ifelse(!is.na(tableData$unionColor), 
                                                   paste0('<button title="Union list" type="button" class="btn btn-default action-button" ',
                                                          'data-inputid=', ns("union"), ' data-id=', tableData$key, ' onclick="activateTableLink(this);"', 
                                                          '><i class="fa fa-star table-icon-', tableData$unionColor ,'"></i></button>'), ""),
                                            # Button to occurrence
                                            ifelse(!is.na(tableData$occurColor), 
                                                   paste0('<button title="Occurrence" type="button" class="btn btn-default action-button" ',
                                                          'data-inputid=', ns("occur"), ' data-id=', tableData$key, ' onclick="activateTableLink(this);"', 
                                                          '><i class="fa fa-play table-icon-', tableData$occurColor ,'"></i></button>'), ""),
                                            '</div>')
                   
                   # Add "more" column in the correct position
                   nbCol <- ncol(tableData)
                   insert_pos <- nbCol - 3
                   tableData <- tableData %>% select(colnames(tableData)[append(1:nbCol[-nbCol], nbCol, after = insert_pos)])
                   
                   columnNames <- displayName(colnames(tableData))
                   names(columnNames) <- tools::toTitleCase(names(columnNames))
                   
                   # Rename GBIF Taxonomic ID (Taxonkey) -> GBIF taxonkey
                   gbifIdx <- which(colnames(tableData) == "gbifLink")
                   if (length(gbifIdx) == 1) {
                     names(columnNames)[gbifIdx] <- "GBIF taxonkey"
                   }
                   
                   columnsHide <- which(colnames(tableData) %in% c("key", "unionColor", "occurColor")) - 1
                   speciesCol <- which(colnames(tableData) == "species") - 1
                   vernacularCol <- which(colnames(tableData) == "vernacular_name_col") - 1
                   gbifCol <- which(colnames(tableData) == "gbifLink") - 1
                   firstObsCol <- which(colnames(tableData) == "first_observed") - 1
                   pathwayCol <- which(colnames(tableData) == "pathway") - 1
                   sourceCol <- which(colnames(tableData) == "sourceLink") - 1
                   
                   
                   DT::datatable(tableData, rownames = FALSE,
                                 selection = "none",
                                 colnames = columnNames,
                                 escape = FALSE, # display HTML code
                                 extensions = "FixedColumns",
                                 options = list(
                                   pageLength = 5,
                                   scrollX = TRUE,
                                   autoWidth = TRUE,
                                   fixedColumns = list(leftColumns = 2),
                                   columnDefs = list(
                                     list(visible = FALSE, targets = columnsHide),
                                     list(width = "165px", targets = speciesCol),
                                     list(width = "145px", targets = vernacularCol),
                                     list(width = "135px", targets = gbifCol),
                                     list(className = "first-obs-col", targets = firstObsCol),
                                     list(width = "250px", targets = pathwayCol),
                                     list(width = "155px", targets = sourceCol)
                                   )
                                 )
                   )
                   
                 })
                 
                 
                 observeEvent(input$union, {
                   
                   selectedKey(paste0("reporting_", input$union))
                   
                 })
                 
                 observeEvent(input$occur, {
                   
                   selectedKey(paste0("observations_", input$occur))
                   
                 })
                 
                 return(reactive(selectedKey()))
                 
               })
  
} 



#' Shiny module for creating the table \code{\link{tableIndicators}} - UI side
#' @inheritParams welcomeSectionServer
#' @return UI object
#' 
#' @author mvarewyck
#' @import shiny
#' @importFrom DT DTOutput
#' @importFrom htmltools div
#' @export
tableIndicatorsUI <- function(id) {
  
  ns <- NS(id)
  
  tagList(
    tags$div(class = "checklist-table-controls",
             
             uiOutput(ns("tableLegendLink")),
             conditionalPanel("input.tableShowLegend % 2 == 1", ns = ns,
                              wellPanel(
                                uiOutput(ns("tableLegendText"))              
                              )
             ),
             uiOutput(ns("tableOverviewLink")),
             conditionalPanel("input.tableShowOverview % 2 == 1", ns = ns,
                              wellPanel(
                                uiOutput(ns("tableOverviewText"))
                              )
             )
    ),
    tags$div(class = "checklist-table-container",
             DTOutput(ns("table"))
    )
  )
  
}