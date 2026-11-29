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
                                           tags$div(class = "species-section-card",
                                                    plotTriasUI(id = "indicators_gamObservations", showPlotDefault = TRUE)
                                           ),
                                           tags$div(class = "species-section-card",
                                                    plotTriasUI(id = "indicators_gamOccupancy", showPlotDefault = TRUE)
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
                                           tags$div(class = "species-section-card",
                                                    uiOutput("species_managementContent")
                                           )
                                  ),
                                  
                                  tabPanel(titleModuleUI(id = "species_more"), 
                                           value = "species_more",
                                           tabsetPanel(id = "species_more",
                                                       tabPanel(titleModuleUI(id = "species_habitats"), value = "species_habitats"),
                                                       tabPanel(titleModuleUI(id = "species_links"), value = "species_links",
                                                                tags$div(class = "species-section-card",
                                                                         htmlSectionUI("links")
                                                                )
                                                       ),
                                                       tabPanel(titleModuleUI(id = "species_risk_assessment"), value = "species_risk_management",
                                                                tags$div(class = "species-section-card",
                                                                         htmlSectionUI("risk_assessment")
                                                                )
                                                       ),
                                                       tabPanel(titleModuleUI(id = "species_images"), value = "species_images")
                                           )
                                  )
                      ),
                      
                      # Safe helper: ONLY tucks extra <p>/<ul>/<ol> text under the blue button; never touches inputs/filters
                      tags$script(HTML('
                        (function() {
                          function getToggleLabel() {
                            var activeLang = document.querySelector("#translate_nl.active, #translate_fr.active, #translate_en.active");
                            var id = activeLang ? activeLang.id : "";
                            if (id === "translate_nl") return "Methodologie & voetnoten";
                            if (id === "translate_fr") return "Méthodologie & notes";
                            return "Methodology & details";
                          }

                          function collapseTextOnly() {
                            var container = document.getElementById("species_main_col");
                            if (!container) return;

                            // Split multiple blue headings inside a single module (e.g., Occupancy map + bar chart) into separate white cards
                            container.querySelectorAll(".species-section-card").forEach(function(card) {
                              var headings = Array.from(card.querySelectorAll("h2, h3, h4"));
                              if (headings.length > 1) {
                                for (var i = 1; i < headings.length; i++) {
                                  var h = headings[i];
                                  if (h.closest(".well, .modal, .panel")) continue;
                                  var newCard = document.createElement("div");
                                  newCard.className = "species-section-card";
                                  card.parentNode.insertBefore(newCard, card.nextSibling);
                                  while (h) {
                                    var next = h.nextSibling;
                                    newCard.appendChild(h);
                                    h = next;
                                  }
                                }
                              }
                            });

                            // Tuck extra description text (after first summary line) under the blue pill button
                            container.querySelectorAll(".species-section-card").forEach(function(card) {
                              if (card.dataset.textCollapsed === "true") return;
                              var heading = card.querySelector("h2, h3, h4");
                              if (!heading) return;

                              var textNodes = [];
                              var curr = heading.nextSibling;
                              while (curr) {
                                if (curr.nodeType === 1) {
                                  // Stop immediately at ANY filter box, row, input, button, plot, map, or table
                                  if (curr.matches(".well, .row, .form-group, .shiny-input-container, .shiny-plot-output, .plotly, .leaflet, .datatables, table, button, details") ||
                                      curr.querySelector("input, select, .well, .plotly, .leaflet, table, img, svg")) {
                                    break;
                                  }
                                  if (curr.matches("p, ul, ol, div, span") && curr.textContent.trim().length > 0) {
                                    textNodes.push(curr);
                                  }
                                } else if (curr.nodeType === 3 && curr.textContent.trim().length > 0) {
                                  textNodes.push(curr);
                                }
                                curr = curr.nextSibling;
                              }

                              // Keep the 1st short summary visible; put remaining description/footnotes under the blue button
                              if (textNodes.length <= 1) return;

                              var toHide = textNodes.slice(1);
                              var details = document.createElement("details");
                              details.className = "indicator-methodology-details";

                              var summary = document.createElement("summary");
                              summary.className = "indicator-methodology-toggle";
                              summary.innerHTML = "<i class=\\"fa fa-info-circle\\"></i> <span>" + getToggleLabel() + "</span>";
                              details.appendChild(summary);

                              var body = document.createElement("div");
                              body.className = "indicator-methodology-body";

                              toHide[0].parentNode.insertBefore(details, toHide[0]);
                              toHide.forEach(function(n) {
                                if (n.nodeType === 3) {
                                  var p = document.createElement("p");
                                  p.textContent = n.textContent.trim();
                                  body.appendChild(p);
                                  n.remove();
                                } else {
                                  body.appendChild(n);
                                }
                              });
                              details.appendChild(body);
                              card.dataset.textCollapsed = "true";
                            });
                          }

                          $(document).on("shiny:value shown.bs.tab", function() {
                            setTimeout(collapseTextOnly, 80);
                          });
                          setTimeout(collapseTextOnly, 350);
                        })();
                      '))
                    )
           ),
           
           footerSectionUI(id = "species", showReport = TRUE)
  )
)