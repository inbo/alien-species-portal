# Server and UI module for the GRIIS tab (Species Information)
#
# Author: mvarewyck
###############################################################################


#' GRIIS species detail - server module
#'
#' Shows a two-column (field, value) table with GRIIS checklist detail
#' for the currently selected species
#' @inheritParams plotModuleServer
#' @param exotenData data.frame, as read from \code{\link{loadTabularData}}
#' @param species reactive character, scientific name of the currently selected species
#' @param language reactive character, currently selected UI language
#' @return no return value
#'
#' @author mvarewyck
#' @export
griisServer <- function(id, exotenData, species, language) {
  
  moduleServer(id, function(input, output, session) {
    
    output$table <- DT::renderDT({
      
      req(species())
      language()
      
      # `input$species_choice` is a taxonKey from the occurrence cube (be_alientaxa_info.csv),
      # a different id space than exotenData$key - species name is the only reliable join field
      row <- exotenData[exotenData$species == species() & exotenData$locality == "België", ]
      
      validate(need(nrow(row) > 0, translate("noData")$title))
      
      vernacularName <- row[[paste0("vernacular_name_", language())]][1]
      
      # Translate habitat, degree of establishment, and pathways using the active language
      habitatVal <- translate(row$habitat[1])$title
      if (is.null(habitatVal) || !nzchar(habitatVal)) habitatVal <- row$habitat[1]
      
      doeVal <- translate(row$degree_of_establishment[1])$title
      if (is.null(doeVal) || !nzchar(doeVal)) doeVal <- row$degree_of_establishment[1]
      
      pw1Val <- translate(row$pathway_level1[1])$title
      if (is.null(pw1Val) || !nzchar(pw1Val)) pw1Val <- row$pathway_level1[1]
      
      pw2Key <- paste(row$pathway_level1[1], row$pathway_level2[1], sep = "_")
      pw2Val <- translate(pw2Key)$title
      if (is.null(pw2Val) || !nzchar(pw2Val)) pw2Val <- row$pathway_level2[1]
      
      pathway <- if (is.na(row$pathway_level2[1]) || !nzchar(row$pathway_level2[1])) {
        pw1Val
      } else {
        paste(pw1Val, pw2Val, sep = ": ")
      }
      
      # Same columns (and labels) as the Checklist Indicators > Taxa table
      labelKeys <- c("species", "vernacular_name_col", "gbifLink", "habitat",
                     "first_observed", "last_observed", "degree_of_establishment", "pathway",
                     "sourceLink")
      fieldLabels <- tools::toTitleCase(names(displayName(labelKeys)))
      gbifIdx <- which(labelKeys == "gbifLink")
      if (length(gbifIdx) == 1) {
        fieldLabels[gbifIdx] <- "GBIF taxonkey"
      }
      
      values <- c(row$species[1], vernacularName, row$gbifLink[1], habitatVal,
                  row$first_observed[1], row$last_observed[1], doeVal,
                  pathway, row$sourceLink[1])
      
      DT::datatable(
        data.frame(field = fieldLabels, value = values),
        rownames = FALSE, colnames = c("", ""), escape = FALSE,
        options = list(dom = "t", paging = FALSE)
      )
      
    })
    
  })
  
}


#' GRIIS species detail - module UI
#'
#' @inheritParams plotModuleServer
#' @return UI object
#'
#' @author mvarewyck
#' @export
griisUI <- function(id) {

  ns <- NS(id)

  DT::dataTableOutput(ns("table"))

}
