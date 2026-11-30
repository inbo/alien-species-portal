# Checklists page
# 
# Author: mvarewyck
###############################################################################

tagList(
  
  # 1. Curved Woodland Hero Banner + Floating Filter Card
  tags$div(class = "species-hero-wrapper checklist-hero-wrapper",
           tags$div(class = "species-hero-banner",
                    tags$div(class = "container",
                             welcomeSectionUI(id = "checklist")
                    )
           ),
           tags$div(class = "container",
                    tags$div(class = "checklist-filter-card",
                             
                             # Top row: Taxa search + Vernacular checkbox
                             selectizeInput(
                               inputId = "exoten_taxa",
                               label = NULL,
                               choices = NULL,
                               multiple = TRUE,
                               width = "100%"
                             ),
                             checkboxInput(
                               inputId = "exoten_searchVernacular",
                               label = translate("vernacular_name")$title
                             ),
                             
                             # Primary 4 filters in a single row
                             fluidRow(
                               column(3, filterSelectUI(id = "habitat")),
                               column(3, filterSelectUI(id = "pw_level1")),
                               column(3, filterSelectUI(id = "doe")),
                               column(3, filterSelectUI(id = "native_continent"))
                             ),
                             
                             # Expandable "More" filters row
                             tags$div(class = "checklist-more-toggle",
                                      actionLink(
                                        "exoten_more",
                                        label = "More",
                                        icon = icon("angle-double-down", class = "green-icon")
                                      )
                             ),
                             
                             conditionalPanel(
                               condition = "input.exoten_more % 2 == 1",
                               tags$div(class = "checklist-extra-filters",
                                        fluidRow(
                                          column(3,
                                                 tags$div(class = "selection-btn-wrapper",
                                                          actionButton(
                                                            "exoten_timeButton",
                                                            label = "All years",
                                                            icon = icon("caret-down"),
                                                            width = "100%"
                                                          ),
                                                          tags$span(id = "time-popup")
                                                 )
                                          ),
                                          column(3, filterSelectUI(id = "pw_level2")),
                                          column(3, filterSelectUI(id = "union")),
                                          column(3, filterSelectUI(id = "native_range"))
                                        ),
                                        fluidRow(
                                          column(3, filterSelectUI(id = "region")),
                                          column(3, filterSelectUI(id = "source"))
                                        )
                               )
                             )
                    )
           )
  ),
  
  # 2. Live 4-Card KPI Summary Strip
  tags$div(class = "container checklist-kpi-container",
           uiOutput("checklist_kpi_cards")
  ),
  
  # 3. Main Content Tabs & White Section Cards
  tags$div(id = "checklist_main_col",
           class = "container checklist-workspace",
           
           tabsetPanel(
             id = "exoten_tabs",
             
             tabPanel(
               value = "checklist_taxa",
               titleModuleUI(id = "checklist_taxa"),
               tags$div(class = "species-section-card",
                        tableIndicatorsUI("checklist")
               )
             ),
             
             tabPanel(
               value = "checklist_trend",
               titleModuleUI(id = "checklist_trend"),
               tags$div(class = "species-section-card",
                        plotTriasUI(id = "checklist-count")
               ),
               tags$div(class = "species-section-card",
                        plotTriasUI(id = "checklist-cum")
               ),
               tags$div(class = "species-section-card",
                        countOccupancyUI(id = "checklist")
               ),
               tags$div(class = "species-section-card",
                        target6UI(id = "checklist")
               )
             ),
             
             tabPanel(
               value = "checklist_pathways",
               titleModuleUI(id = "checklist_pathways"),
               tags$div(class = "species-section-card",
                        plotTriasUI(id = "checklist_tablePathway", outputType = "table", exportGraph = FALSE)
               ),
               tags$div(class = "species-section-card",
                        plotTriasUI(id = "checklist_pathway1")
               ),
               tags$div(class = "species-section-card",
                        plotTriasUI(id = "checklist_pathway1Trend")
               ),
               tags$div(class = "species-section-card",
                        plotTriasUI(id = "checklist_pathway2")
               ),
               tags$div(class = "species-section-card",
                        plotTriasUI(id = "checklist_pathway2Trend")
               )
             ),
             
             tabPanel(
               value = "checklist_origin",
               titleModuleUI(id = "checklist_origin"),
               tags$div(class = "species-section-card",
                        plotTriasUI(id = "checklist_yearNativeRange")
               )
             )
           ),
           
           # Collapsible "More information" toggle helper (matches Species page)
           tags$script(HTML('
             (function() {
               function getToggleLabel() {
                 var activeLang = document.querySelector("#translate_nl.active, #translate_fr.active, #translate_en.active");
                 var id = activeLang ? activeLang.id : "";
                 if (id === "translate_nl") return "Meer informatie";
                 if (id === "translate_fr") return "Plus d\x27informations";
                 return "More information";
               }

               function updateAllLabels() {
                 var label = getToggleLabel();
                 document.querySelectorAll("#checklist_main_col .indicator-methodology-toggle span").forEach(function(span) {
                   if (span.textContent !== label) span.textContent = label;
                 });
               }

               function collapseChecklistText() {
                 var container = document.getElementById("checklist_main_col");
                 if (!container) return;

                 container.querySelectorAll(".species-section-card").forEach(function(card) {
                   var heading = card.querySelector("h2, h3, h4");
                   if (!heading) return;

                   var firstWidget = card.querySelector(".well, .shiny-input-container, .shiny-plot-output, .plotly, .leaflet, .datatables, table");

                   var candidates = Array.from(card.querySelectorAll("p, ul, ol, .help-block, div, span")).filter(function(el) {
                     if (el.closest(".well, .indicator-methodology-details, .datatables, table, .leaflet, .plotly, h2, h3, h4")) return false;
                     if (el.contains(heading) || (firstWidget && el.contains(firstWidget))) return false;
                     if (el.querySelector("input, select, button, .well, .plotly, .leaflet, .shiny-plot-output, .shiny-image-output, table, img, svg, h2, h3, h4")) return false;
                     if (!el.textContent || el.textContent.trim().length === 0) return false;
                     var afterHeading = Boolean(heading.compareDocumentPosition(el) & Node.DOCUMENT_POSITION_FOLLOWING);
                     var beforeWidget = !firstWidget || Boolean(el.compareDocumentPosition(firstWidget) & Node.DOCUMENT_POSITION_FOLLOWING);
                     return afterHeading && beforeWidget;
                   });

                   var textNodes = candidates.filter(function(el) {
                     return !candidates.some(function(other) { return other !== el && other.contains(el); });
                   });

                   if (textNodes.length === 0) {
                     updateAllLabels();
                     return;
                   }

                   var details = card.querySelector(".indicator-methodology-details");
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
                 clearTimeout(window._checklistCollapseTimer);
                 window._checklistCollapseTimer = setTimeout(collapseChecklistText, 120);
               });
               var mainCol = document.getElementById("checklist_main_col");
               if (mainCol) {
                 observer.observe(mainCol, { childList: true, subtree: true });
               }

               $(document).on("click", "#translate_en, #translate_fr, #translate_nl", function() {
                 setTimeout(updateAllLabels, 100);
                 setTimeout(collapseChecklistText, 300);
               });

               $(document).on("shiny:value shown.bs.tab", function() {
                 setTimeout(collapseChecklistText, 100);
               });
               setTimeout(collapseChecklistText, 350);
             })();
           '))
  ),
  
  footerSectionUI(id = "checklist")
)