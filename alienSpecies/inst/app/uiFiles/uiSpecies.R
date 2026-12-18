# Species page
# 
# Author: mvarewyck
###############################################################################

tagList(
  
  
  # 1. Curved Woodland Hero Banner + Floating Filter Card
  tags$div(class = "species-hero-wrapper",
           tags$div(class = "species-hero-banner",
                    tags$div(class = "container",
                             welcomeSectionUI(id = "species")
                    )
           ),
           tags$div(class = "container",
                    tags$div(class = "species-filter-card",
                             selectizeInput(
                               inputId = "species_choice",
                               label = NULL,
                               choices = NULL,
                               width = "100%",
                               options = list(
                                 placeholder = switch(
                                   results$language,
                                   "nl" = "Selecteer een soort",
                                   "fr" = "Sélectionnez une espèce",
                                   "Select a species"
                                 )
                               )
                             ),
                             checkboxInput(inputId = "species_searchVernacular", label = translate("vernacular_name")$title),
                             selectInput(
                               inputId = "species_gewest",
                               label = NULL,
                               choices = setNames(
                                 c("flanders", "wallonia", "brussels"),
                                 translate(c("flanders", "wallonia", "brussels"))$title
                               ),
                               selected = c("flanders", "wallonia", "brussels"),
                               multiple = TRUE,
                               width = "100%"
                             ),
                             uiOutput("missingFilters_message")
                    ),
                    # Disclaimer
                    uiOutput("species_disclaimer")
           )
  ),
  
  # 2. Main Workspace: Left Species Card (Photo + GRIIS) + Right Sub-tabs
  tags$div(class = "container species-workspace",
           
           tags$div(class = "species-workspace-flex",
                    
                    # Left Sidebar Card (aligned with top of the first right card)
                    tags$div(class = "species-sidebar-wrapper",
                             tags$div(class = "species-profile-card",
                                      uiOutput("species_photo_box"),
                                      tags$div(class = "species-griis-summary",
                                               griisUI("griis"),
                                               tags$script(HTML("
                                                 (function() {
                                                   var labelMap = {
                                                     // English
                                                     'common names': 'Common names',
                                                     'gbif taxonomic id (taxonkey)': 'GBIF taxonkey',
                                                     'year of first observation': 'First observation',
                                                     'year of last observation': 'Last observation',
                                                     'degree of establishment': 'Establishment',
                                                     // Dutch
                                                     'gangbare namen': 'Gangbare namen',
                                                     'gbif taxonomisch id (taxonkey)': 'GBIF taxonkey',
                                                     'gbif taxonomische id (taxonkey)': 'GBIF taxonkey',
                                                     'jaar van eerste waarneming': 'Eerste waarneming',
                                                     'jaar van laatste waarneming': 'Laatste waarneming',
                                                     'mate van vestiging': 'Vestiging',
                                                     // French
                                                     'noms communs': 'Noms communs',
                                                     'id taxonomique gbif (taxonkey)': 'Taxonkey GBIF',
                                                     'identifiant taxonomique gbif (taxonkey)': 'Taxonkey GBIF',
                                                     'année de première observation': 'Première observation',
                                                     'année de dernière observation': 'Dernière observation',
                                                     'degré d\\'établissement': 'Établissement',
                                                     'voie d\\'introduction': 'Introduction'
                                                   };
                                                   var target = document.querySelector('.species-griis-summary');
                                                   if (!target) return;

                                                   var observer = new MutationObserver(function() {
                                                     observer.disconnect();
                                                     target.querySelectorAll('table tbody td:first-child').forEach(function(td) {
                                                       var key = td.textContent.trim().toLowerCase();
                                                       if (labelMap[key] && td.textContent.trim() !== labelMap[key]) {
                                                         td.textContent = labelMap[key];
                                                       }
                                                     });
                                                     observer.observe(target, { childList: true, subtree: true });
                                                   });

                                                   observer.observe(target, { childList: true, subtree: true });
                                                 })();
                                               "))
                                      )
                             )
                    ),
                    
                    # Right Content Area
                    tags$div(
                      id = "species_main_col",
                      class = "species-main-content",
                      
                      tabsetPanel(id = "species_tabs",
                                  
                                  tabPanel(titleModuleUI(id = "species_observations"),
                                           value = "species_observations", 
                                           tags$div(class = "species-section-card",
                                                    mapCubeUI(id = "observations", showPeriod = TRUE)
                                           )
                                  ),
                                  
                                  tabPanel(titleModuleUI(id = "species_indicators"),
                                           value = "species_indicators",
                                           tags$div(class = "species-section-card gam-combined-card",
                                                    tags$div(class = "gam-col gam-col-left",
                                                             plotTriasUI(id = "indicators_gamObservations", showPlotDefault = TRUE)
                                                    ),
                                                    tags$div(class = "gam-col gam-col-right",
                                                             plotTriasUI(id = "indicators_gamOccupancy", showPlotDefault = TRUE)
                                                    )
                                           ),
                                           tags$div(class = "species-section-card",
                                                    mapRegionsUI(id = "indicators_facet", showUnit = FALSE, facet = TRUE)
                                           )
                                  ),
                                  
                                  tabPanel(titleModuleUI(id = "species_risk_maps"), value = "species_risk_maps",
                                           tags$div(class = "species-section-card",
                                                    mapRasterUI("risk")
                                           )
                                  ),
                                  
                                  tabPanel(titleModuleUI(id = "species_reporting"), 
                                           value = "species_reporting",
                                           tags$div(class = "species-section-card",
                                                    mapCubeUI(id = "reporting_t01")
                                           )
                                  ),
                                  
                                  tabPanel(titleModuleUI(id = "species_management"),
                                           value = "species_management",
                                           tags$div(class = "species-section-card species-static-html-card",
                                                    uiOutput("species_managementContent")
                                           )
                                  ),
                                  
                                  tabPanel(titleModuleUI(id = "species_more"), 
                                           value = "species_more",
                                           tabsetPanel(id = "species_more",
                                                       tabPanel(titleModuleUI(id = "species_habitats"), value = "species_habitats"),
                                                       tabPanel(titleModuleUI(id = "species_links"), value = "species_links",
                                                                
                                                                tags$div(class = "species-section-card species-static-html-card",
                                                                         
                                                                         htmlSectionUI("links")
                                                                )
                                                       ),
                                                       tabPanel(titleModuleUI(id = "species_risk_assessment"), value = "species_risk_management",
                                                                tags$div(class = "species-section-card species-static-html-card",
                                                                         htmlSectionUI("risk_assessment")
                                                                )
                                                       ),
                                                       tabPanel(titleModuleUI(id = "species_images"), value = "species_images")
                                           )
                                  )
                      ),
                      
                      # Safe helper: tucks ALL description text under each blue heading into a clickable toggle box
                      tags$script(HTML('
  (function() {
    function getToggleLabel() {
      var el = document.getElementById("more_info_label");
      var txt = el ? el.textContent.trim() : "";
      return txt || "More information";
    }

    function updateAllLabels() {
      var label = getToggleLabel();
      document.querySelectorAll(".indicator-methodology-toggle span").forEach(function(span) {
        if (span.textContent !== label) span.textContent = label;
      });
    }

    function collapseTextOnly() {
      var container = document.getElementById("species_main_col");
      if (!container) return;

      // 1. Split multiple blue headings inside a single module into separate white cards
      //    (skip static HTML documents and combined side-by-side cards so they stay intact)
      container.querySelectorAll(".species-section-card:not(.species-static-html-card):not(.gam-combined-card)").forEach(function(card) {

        var headings = Array.from(card.querySelectorAll("h2, h3, h4")).filter(function(h) {
          if (
            h.classList.contains("shiny-output-error-validation") ||
            h.closest(".well, .modal, .panel, .shiny-output-error, .shiny-output-error-validation, [id$=\x27-plotMessage\x27]")
          ) return false;
          return true;
        });
        if (headings.length > 1) {
          for (var i = 1; i < headings.length; i++) {
            var h = headings[i];
            var newCard = document.createElement("div");
            newCard.className = "species-section-card";
            card.parentNode.insertBefore(newCard, card.nextSibling);
            var moveTarget = h.parentElement && h.parentElement !== card && !h.parentElement.querySelector("h2, h3, h4")
              ? h.parentElement : h;
            while (moveTarget) {
              var next = moveTarget.nextSibling;
              newCard.appendChild(moveTarget);
              moveTarget = next;
            }
          }
        }
      });

      // 2. Tuck ALL description text under each blue heading into a clickable toggle box
      //    (skip static HTML documents; for combined GAM cards, target the first column only)
      container.querySelectorAll(".species-section-card:not(.species-static-html-card)").forEach(function(card) {
        var scope = card.classList.contains("gam-combined-card")
          ? (card.querySelector(".gam-col:first-child") || card)
          : card;

        var heading = scope.querySelector("h2, h3, h4");

        if (!heading) return;

        var firstWidget = scope.querySelector(".well, .shiny-input-container, .shiny-spinner-output-container, .shiny-plot-output, .plotly, .leaflet, .datatables, table, [id$=\x27-plotMessage\x27], [id$=\x27-spacePlotMessage\x27]");

        // Find any text-only elements (p, ul, ol, .help-block, or leaf div/span) between heading and firstWidget
        var candidates = Array.from(scope.querySelectorAll("p, ul, ol, .help-block, div, span")).filter(function(el) {
          if (el.closest(".well, .indicator-methodology-details, .datatables, table, .leaflet, .plotly, h2, h3, h4, [id$=\x27-plotMessage\x27], [id$=\x27-spacePlotMessage\x27], .no-data-message")) return false;
          if (el.classList.contains("no-data-message") || (el.id && (el.id.endsWith("-plotMessage") || el.id.endsWith("-spacePlotMessage")))) return false;
          if (el.contains(heading) || (firstWidget && el.contains(firstWidget))) return false;
          if (el.querySelector("input, select, button, .well, .plotly, .leaflet, .shiny-plot-output, .shiny-image-output, .shiny-spinner-output-container, table, img, svg, h2, h3, h4, .no-data-message, [id$=\x27-plotMessage\x27], [id$=\x27-spacePlotMessage\x27]")) return false;
          if (!el.textContent || el.textContent.trim().length === 0) return false;
          var afterHeading = Boolean(heading.compareDocumentPosition(el) & Node.DOCUMENT_POSITION_FOLLOWING);
          var beforeWidget = !firstWidget || Boolean(el.compareDocumentPosition(firstWidget) & Node.DOCUMENT_POSITION_FOLLOWING);
          return afterHeading && beforeWidget;
        });

        // Keep only outermost text blocks (avoid moving a child inside an already-selected parent)
        var textNodes = candidates.filter(function(el) {
          return !candidates.some(function(other) { return other !== el && other.contains(el); });
        });

        if (textNodes.length === 0) {
          updateAllLabels();
          return;
        }

        // Reuse existing details box if Shiny added more text asynchronously (like the TriAS documentation link)
        var details = scope.querySelector(".indicator-methodology-details");
        var body;
        if (!details) {
          details = document.createElement("details");
          details.className = "indicator-methodology-details";

          var summary = document.createElement("summary");
          summary.className = "indicator-methodology-toggle";
          summary.innerHTML = "<i class=\\"fa fa-info-circle\\"></i> <span>" + getToggleLabel() + "</span>";
          details.appendChild(summary);

          body = document.createElement("div");
          body.className = "indicator-methodology-body";
          details.appendChild(body);

          textNodes[0].parentNode.insertBefore(details, textNodes[0]);
        } else {
          body = details.querySelector(".indicator-methodology-body");
        }

        textNodes.forEach(function(n) {
          body.appendChild(n);
        });

        updateAllLabels();
      });
    }

    var observer = new MutationObserver(function() {
      clearTimeout(window._speciesCollapseTimer);
      window._speciesCollapseTimer = setTimeout(collapseTextOnly, 120);
    });
    var mainCol = document.getElementById("species_main_col");
    if (mainCol) {
      observer.observe(mainCol, { childList: true, subtree: true });
    }


    // Keep both GAM conditionalPanels collapsed/expanded in sync when clicking the shared title
    $(document).on("click", "#indicators_gamObservations-linkPlotTrias", function() {
      var rightLink = document.getElementById("indicators_gamOccupancy-linkPlotTrias");
      if (rightLink) {
        rightLink.click();
      }
    });

    $(document).on("click", "#translate_en, #translate_fr, #translate_nl", function() {
      setTimeout(updateAllLabels, 100);
      setTimeout(collapseTextOnly, 300);
    });

    $(document).on("shiny:value shown.bs.tab", function() {
      setTimeout(collapseTextOnly, 100);
    });

    setTimeout(collapseTextOnly, 350);
  })();
'))
                    )
           ),
           
           footerSectionUI(id = "species", showReport = TRUE)
  )
  
)