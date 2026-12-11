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
      
      row <- exotenData[exotenData$species == species() & exotenData$locality == "België", ]
      
      validate(need(nrow(row) > 0, translate("noData")$title))
      
      isMissingVal <- function(x) {
        is.null(x) || length(x) == 0 || is.na(x) ||
          !nzchar(trimws(as.character(x))) ||
          toupper(trimws(as.character(x))) %in% c("NA", "NAN", "NULL")
      }
      
      safeTranslate <- function(x) {
        if (isMissingVal(x)) return(NA_character_)
        res <- tryCatch(translate(as.character(x)), error = function(e) NULL)
        if (is.list(res) && !is.null(res$title) && length(res$title) > 0 &&
            !isMissingVal(res$title[1])) {
          as.character(res$title[1])
        } else {
          as.character(x)
        }
      }
      
      vernacularName <- row[[paste0("vernacular_name_", language())]][1]
      habitatVal <- safeTranslate(row$habitat[1])
      doeVal <- safeTranslate(row$degree_of_establishment[1])
      
      pw1Raw <- row$pathway_level1[1]
      pw2Raw <- row$pathway_level2[1]
      pw1Val <- safeTranslate(pw1Raw)
      
      pathway <- if (isMissingVal(pw1Raw)) {
        NA_character_
      } else if (isMissingVal(pw2Raw)) {
        pw1Val
      } else {
        pw2Val <- safeTranslate(paste(pw1Raw, pw2Raw, sep = "_"))
        if (identical(pw2Val, paste(pw1Raw, pw2Raw, sep = "_"))) {
          pw2Val <- safeTranslate(pw2Raw)
        }
        paste(pw1Val, pw2Val, sep = ": ")
      }
      
      labelKeys <- c("species", "vernacular_name_col", "gbifLink", "habitat",
                     "first_observed", "last_observed", "degree_of_establishment", "pathway",
                     "sourceLink")
      fieldLabels <- tools::toTitleCase(names(displayName(labelKeys)))
      gbifIdx <- which(labelKeys == "gbifLink")
      if (length(gbifIdx) == 1) {
        fieldLabels[gbifIdx] <- "GBIF taxonkey"
      }
      
      values <- c(
        as.character(row$species[1]),
        as.character(vernacularName),
        as.character(row$gbifLink[1]),
        habitatVal,
        as.character(row$first_observed[1]),
        as.character(row$last_observed[1]),
        doeVal,
        pathway,
        as.character(row$sourceLink[1])
      )
      
      # Normalize all missing / "NA" values consistently to "—" (strip names so data.frame never fails)
      values <- vapply(values, function(v) {
        if (isMissingVal(v)) "\u2014" else as.character(v)
      }, character(1), USE.NAMES = FALSE)
      
      fieldLabels <- unname(as.character(fieldLabels))
      fieldLabels[is.na(fieldLabels)] <- ""
      
      DT::datatable(
        data.frame(field = fieldLabels, value = values, row.names = NULL, stringsAsFactors = FALSE),
        rownames = FALSE,
        colnames = c("", ""),
        escape = FALSE,
        selection = "none",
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
