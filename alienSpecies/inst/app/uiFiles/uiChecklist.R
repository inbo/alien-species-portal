# Checklists page
# 
# Author: mvarewyck
###############################################################################

tagList(
  
  # 1. Curved Banner + Floating Filter Card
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
           
           
           # Safe helper: tucks description text under each blue heading into a toggle box,
           # ensures cards on the active tab are expanded by default, and fits Plotly widgets
           tags$script(HTML('
             (function() {
               function getToggleLabel() {
                 var el = document.getElementById("more_info_label");
                 var txt = el ? el.textContent.trim() : "";
                 return txt || "More information";
               }

               function updateAllLabels() {
                 var label = getToggleLabel();
                 document.querySelectorAll("#checklist_main_col .indicator-methodology-toggle span").forEach(function(span) {
                   if (span.textContent !== label) span.textContent = label;
                 });
               }

               function fitPlotlyWidgets() {
                 window.dispatchEvent(new Event("resize"));
                 if (window.Plotly) {
                   document.querySelectorAll("#checklist_main_col .js-plotly-plot").forEach(function(plotEl) {
                     try { window.Plotly.Plots.resize(plotEl); } catch (e) {}
                   });
                 }
               }

               function initDefaultExpandedCards() {
                 var container = document.getElementById("checklist_main_col");
                 if (!container) return;

                 var openedAny = false;
                 container.querySelectorAll(".tab-pane.active .species-section-card").forEach(function(card) {
                   if (card.dataset.defaultExpandedInit === "true") return;

                   var heading = card.querySelector("h1, h2, h3, h4");
                   var toggleLink = heading ? heading.querySelector("a") : card.querySelector("a.action-button");
                   if (!toggleLink) return;

                   // Wait until Shiny actionLink binding is attached
                   if (!toggleLink.classList.contains("shiny-bound-input")) return;

                   // Check if the card currently has NO visible content below the heading
                   var hasVisibleContent = Array.from(card.children).some(function(child) {
                     if (child.contains(heading) || child === heading) return false;
                     return child.offsetHeight > 10 && window.getComputedStyle(child).display !== "none";
                   });

                   if (!hasVisibleContent) {
                     card.dataset.defaultExpandedInit = "true";
                     toggleLink.click();
                     openedAny = true;
                   }
                 });

                 if (openedAny) {
                   setTimeout(fitPlotlyWidgets, 250);
                   setTimeout(collapseChecklistText, 250);
                 }
               }

               function collapseChecklistText() {
                 var container = document.getElementById("checklist_main_col");
                 if (!container) return;

                 // 1. Split multiple blue headings inside a single module into separate white cards
                 //    (ignoring Shiny validation messages like "No data available")
                 container.querySelectorAll(".species-section-card").forEach(function(card) {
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
                 container.querySelectorAll(".species-section-card").forEach(function(card) {
                   var heading = card.querySelector("h2, h3, h4");
                   if (!heading) return;

                   var firstWidget = card.querySelector(".well, .shiny-input-container, .shiny-spinner-output-container, .shiny-plot-output, .shiny-output-error, .shiny-output-error-validation, .plotly, .leaflet, .datatables, table, [id$=\x27-plotMessage\x27]");

                   var candidates = Array.from(card.querySelectorAll("p, ul, ol, .help-block, div, span")).filter(function(el) {
                     if (el.closest(".well, .indicator-methodology-details, .datatables, table, .leaflet, .plotly, h2, h3, h4, .shiny-output-error, .shiny-output-error-validation, [id$=\x27-plotMessage\x27], .no-data-message")) return false;
                     if (el.classList.contains("no-data-message") || el.classList.contains("shiny-output-error") || el.classList.contains("shiny-output-error-validation") || (el.id && el.id.endsWith("-plotMessage"))) return false;
                     if (el.contains(heading) || (firstWidget && el.contains(firstWidget))) return false;
                     if (el.querySelector("input, select, button, .well, .plotly, .leaflet, .shiny-plot-output, .shiny-image-output, .shiny-spinner-output-container, .shiny-output-error, .shiny-output-error-validation, table, img, svg, h2, h3, h4, .no-data-message, [id$=\x27-plotMessage\x27]")) return false;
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
                 window._checklistCollapseTimer = setTimeout(function() {
                   initDefaultExpandedCards();
                   collapseChecklistText();
                 }, 120);
               });
               var mainCol = document.getElementById("checklist_main_col");
               if (mainCol) {
                 observer.observe(mainCol, { childList: true, subtree: true, attributes: true, attributeFilter: ["style", "class"] });
               }

               // Resize Plotly whenever a user expands a card manually
               $(document).on("click", "#checklist_main_col h2 a, #checklist_main_col h3 a, #checklist_main_col h4 a", function() {
                 setTimeout(fitPlotlyWidgets, 80);
               });

               $(document).on("click", "#translate_en, #translate_fr, #translate_nl", function() {
                 setTimeout(updateAllLabels, 100);
                 setTimeout(collapseChecklistText, 300);
               });

               $(document).on("shiny:connected shiny:value shown.bs.tab", function() {
                 [150, 450, 900].forEach(function(delay) {
                   setTimeout(function() {
                     initDefaultExpandedCards();
                     collapseChecklistText();
                     fitPlotlyWidgets();
                   }, delay);
                 });
               });

               setTimeout(function() {
                 initDefaultExpandedCards();
                 collapseChecklistText();
                 fitPlotlyWidgets();
               }, 500);
             })();
           '))
  ),
  
  footerSectionUI(id = "checklist")
)