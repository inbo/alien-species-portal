# Server and UI module for extra DB page
# 
# Author: mvarewyck
###############################################################################


#' Extra DB page - server module
#' 
#' @inheritParams plotModuleServer 
#' @return no return value
#' 
#' @author mvarewyck
#' @export
dbServer <- function(id) {
  
  moduleServer(id, function(input, output, session) {
    
    ns <- session$ns
    
    output$title <- renderUI({
      translate(id = "other_db")$title
    })
    
    output$hero <- renderUI({
      trans <- translate(id = "other_db")
      subtitle <- if (!is.null(trans$description) && !is.na(trans$description) && nzchar(trans$description)) {
        trans$description
      } else {
        "Explore related partner and project dashboards tracking invasive alien species across Belgium."
      }
      
      tagList(
        tags$h1(trans$title),
        tags$p(HTML(subtitle))
      )
    })
    
    output$content <- renderUI({
      
      df <- read.csv(
        system.file("data", "other_dashboards.csv", package = "alienSpecies"),
        stringsAsFactors = FALSE
      )
      
      # Subtle project badge mapping by dashboard id
      badge_map <- c(
        "early_warning" = "LIFE RIPARIAS",
        "mica_db"       = "LIFE MICA",
        "radius_db"     = "RadIUS"
      )
      
      cards <- apply(df, 1, function(db) {
        
        db_id <- as.character(db["id"])
        foto <- list.files(
          path = system.file("app", "www", package = "alienSpecies"),
          pattern = db_id
        )
        
        translation <- translate(id = db["translationId"])
        title <- translation$title
        description <- translation$description
        badge_label <- if (db_id %in% names(badge_map)) badge_map[[db_id]] else NULL
        
        # Localized CTA label
        cta_text <- translate(id = "go_to_dashboard")$title
        if (is.null(cta_text) || is.na(cta_text) || !nzchar(cta_text) || cta_text == "go_to_dashboard") {
          cta_text <- "Go to dashboard"
        }
        
        tags$div(
          class = "db-link-card",
          
          tags$div(
            class = "db-link-image",
            tags$a(
              href = db["url"],
              target = "_blank",
              rel = "noopener noreferrer",
              tags$img(src = foto[1], alt = title)
            )
          ),
          
          tags$div(
            class = "db-link-content",
            
            if (!is.null(badge_label)) {
              tags$span(class = "db-link-badge", badge_label)
            },
            
            tags$h2(
              class = "db-link-title",
              tags$a(
                title,
                href = db["url"],
                target = "_blank",
                rel = "noopener noreferrer"
              )
            ),
            
            tags$p(class = "db-link-desc", HTML(description)),
            
            tags$div(
              class = "db-link-actions",
              tags$a(
                class = "db-cta-btn",
                href = db["url"],
                target = "_blank",
                rel = "noopener noreferrer",
                cta_text,
                icon("arrow-up-right-from-square")
              )
            )
          )
        )
      })
      
      tags$div(
        class = "db-link-wrapper",
        cards
      )
      
    })
    
  })
  
}

#' Extra DB page - module UI
#' 
#' @inheritParams plotModuleServer
#' @return UI object, \code{tabPanel} object that can be included in 
#' \code{navbarPage}
#' 
#' @author mvarewyck
#' @export
dbUI <- function(id) {
  
  ns <- NS(id)
  
  tabPanel(
    title = uiOutput(ns("title")),
    value = "other_db",
    tags$div(
      class = "db-page-wrapper",
      # Full-bleed curved hero banner matching Species & Checklist pages
      tags$div(
        class = "species-hero-wrapper db-hero-wrapper",
        tags$div(
          class = "species-hero-banner",
          tags$div(
            class = "container",
            uiOutput(ns("hero"))
          )
        )
      ),
      # Centered wide horizontal cards
      tags$div(
        class = "db-workspace container",
        uiOutput(ns("content"))
      )
    )
  )  
  
}