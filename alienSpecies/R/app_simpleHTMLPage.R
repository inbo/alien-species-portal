# Server and UI module for FAQ page
# 
# Author: mvarewyck
###############################################################################


#' Simple HTML page - server module
#' 
#' @inheritParams plotModuleServer 
#' @param language reactive value, language
#' @return no return value
#' 
#' @author mvarewyck
#' @export
simpleHTMLPageServer <- function(id, language) {
  
  moduleServer(id, function(input, output, session) {
    
    ns <- session$ns
    
    output$title <- renderUI({
      translate(id = id)$title  
    })
    
    output$hero <- renderUI({
      trans <- translate(id = id)
      subtitle <- if (!is.null(trans$description) && !is.na(trans$description) && nzchar(trans$description)) {
        trans$description
      } else {
        "Find answers about portal functionalities, data downloads, exports, and the TrIAS project."
      }
      
      tagList(
        tags$h1(trans$title),
        tags$p(HTML(subtitle))
      )
    })
    
    htmlSectionServer(
      id = "content",
      species = reactive(toupper(id)),
      language = language
    )
    
  })
  
}

#' Simple HTML page - module UI
#' 
#' @inheritParams plotModuleServer
#' @return UI object, \code{tabPanel} object that can be included in 
#' \code{navbarPage}
#' 
#' @author mvarewyck
#' @export
simpleHTMLPageUI <- function(id) {
  
  ns <- NS(id)
  
  tabPanel(
    title = uiOutput(ns("title")),
    value = id,
    tags$div(
      class = "faq-page-wrapper",
      # Full-bleed curved hero banner
      tags$div(
        class = "species-hero-wrapper faq-hero-wrapper",
        tags$div(
          class = "species-hero-banner",
          tags$div(
            class = "container",
            uiOutput(ns("hero"))
          )
        )
      ),
      # Two-column workspace: Sticky Left Category Menu + Right Accordion Cards
      tags$div(
        class = "faq-workspace container",
        tags$div(
          class = "faq-workspace-flex",
          # Sticky Left Sidebar
          tags$aside(
            class = "faq-sidebar-wrapper",
            tags$div(
              class = "faq-sidebar-card",
              tags$h3(class = "faq-sidebar-title", "Categories"),
              tags$ul(id = ns("category_nav"), class = "faq-category-list")
            )
          ),
          # Right Accordion Content Area
          tags$div(
            id = ns("faq_right_col"),
            class = "faq-main-content",
            htmlSectionUI(id = ns("content"))
          )
        )
      ),
      # Convert rendered FAQ HTML into Category Sidebar (defaulting to Functionalities) + Proposal 1 Accordion Cards
      tags$script(HTML(sprintf("
        (function() {
          var rightColId = '%s';
          var navId = '%s';

          function buildFaqAccordion() {
            var rightCol = document.getElementById(rightColId);
            var navList = document.getElementById(navId);
            if (!rightCol || !navList) return;

            // Find all h2 (categories) and h3 (questions) anywhere inside the right column
            var h2List = Array.from(rightCol.querySelectorAll('h2')).filter(function(el) {
              return !el.classList.contains('faq-category-heading');
            });
            var h3List = Array.from(rightCol.querySelectorAll('h3'));
            if (h3List.length === 0) return;

            // Find the common container that holds the rendered FAQ HTML
            var renderHost = rightCol.querySelector('.shiny-html-output') || h3List[0].parentElement;
            if (!renderHost || renderHost.dataset.faqBuilt === 'true') return;

            // Remove duplicate top h1 (already shown in the curved hero banner)
            rightCol.querySelectorAll('h1').forEach(function(h1) { h1.remove(); });

            // Walk all elements in document order inside renderHost
            var categories = [];
            var currentCat = null;
            var currentBody = null;

            function ensureCategory(titleText) {
              var catId = 'faq-cat-' + (categories.length + 1);
              var section = document.createElement('div');
              section.className = 'faq-category-group';
              section.dataset.category = catId;

              if (titleText) {
                var heading = document.createElement('h2');
                heading.className = 'faq-category-heading';
                heading.textContent = titleText;
                section.appendChild(heading);
              }

              categories.push({ id: catId, title: titleText || 'General', count: 0, el: section });
              return categories[categories.length - 1];
            }

            // Collect all H2s, H3s, and content blocks (P, UL, OL, DIV without nested H2/H3) in order
            var walker = document.createTreeWalker(renderHost, NodeFilter.SHOW_ELEMENT, null, false);
            var elements = [];
            var node;
            while ((node = walker.nextNode())) {
              var tag = node.tagName.toUpperCase();
              if (tag === 'H2' || tag === 'H3') {
                elements.push(node);
              } else if (tag === 'P' || tag === 'UL' || tag === 'OL' || tag === 'BLOCKQUOTE' || tag === 'PRE') {
                // Only add top-level content blocks (skip <p> inside <li>)
                if (!node.closest('li')) {
                  elements.push(node);
                }
              }
            }

            elements.forEach(function(el) {
              var tag = el.tagName.toUpperCase();
              if (tag === 'H2') {
                currentBody = null;
                currentCat = ensureCategory(el.textContent.trim());
              } else if (tag === 'H3') {
                if (!currentCat) {
                  currentCat = ensureCategory('Functionalities');
                }
                var details = document.createElement('details');
                details.className = 'faq-accordion-item';
                if (currentCat.count === 0) {
                  details.setAttribute('open', 'open');
                }

                var summary = document.createElement('summary');
                summary.className = 'faq-accordion-question';
                summary.textContent = el.textContent.trim();

                var body = document.createElement('div');
                body.className = 'faq-accordion-answer';

                details.appendChild(summary);
                details.appendChild(body);
                currentCat.el.appendChild(details);
                currentCat.count++;

                currentBody = body;
              } else if (currentBody) {
                currentBody.appendChild(el.cloneNode(true));
              }
            });

            if (categories.length === 0) return;

            var newContainer = document.createElement('div');
            newContainer.className = 'faq-sections-container';
            categories.forEach(function(cat) {
              if (cat.count > 0) {
                newContainer.appendChild(cat.el);
              }
            });

            renderHost.innerHTML = '';
            renderHost.appendChild(newContainer);
            renderHost.dataset.faqBuilt = 'true';

            // Populate left sidebar with clean rectangular buttons (no count numbers)
            navList.innerHTML = '';

            function selectCategory(catId) {
              navList.querySelectorAll('.faq-cat-btn').forEach(function(btn) {
                btn.classList.toggle('active', btn.dataset.targetCat === catId);
              });
              newContainer.querySelectorAll('.faq-category-group').forEach(function(grp) {
                grp.style.display = (grp.dataset.category === catId) ? '' : 'none';
              });
            }

            var validCategories = categories.filter(function(c) { return c.count > 0; });
            validCategories.forEach(function(cat, idx) {
              var li = document.createElement('li');
              var btn = document.createElement('button');
              btn.type = 'button';
              btn.className = 'faq-cat-btn' + (idx === 0 ? ' active' : '');
              btn.dataset.targetCat = cat.id;
              btn.textContent = cat.title;
              btn.addEventListener('click', function() {
                selectCategory(cat.id);
              });
              li.appendChild(btn);
              navList.appendChild(li);
            });

            if (validCategories.length > 0) {
              selectCategory(validCategories[0].id);
            }
          }

          function initFaq() {
            var rightCol = document.getElementById(rightColId);
            if (!rightCol) {
              setTimeout(initFaq, 150);
              return;
            }
            var observer = new MutationObserver(function() {
              buildFaqAccordion();
            });
            observer.observe(rightCol, { childList: true, subtree: true });
            buildFaqAccordion();
          }

          if (document.readyState === 'loading') {
            document.addEventListener('DOMContentLoaded', initFaq);
          } else {
            initFaq();
          }
        })();
      ", ns("faq_right_col"), ns("category_nav"))))
    )
  )  
  
}