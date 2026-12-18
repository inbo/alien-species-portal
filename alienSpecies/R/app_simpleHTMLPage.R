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
    
    output$categories_title <- renderUI({
      res <- translate(id = "faq_categories")$title
      if (!is.null(res) && !is.na(res) && nzchar(res)) res else "Categories"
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
              tags$h3(class = "faq-sidebar-title", uiOutput(ns("categories_title"), inline = TRUE)),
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
      # Convert rendered FAQ HTML into Category Sidebar + Accordion Cards (re-runs automatically on language switch)
      tags$script(HTML(sprintf("
        (function() {
          var rightColId = '%s';
          var navId = '%s';
          var activeCatIndex = 0;

          function buildFaqAccordion() {
            var rightCol = document.getElementById(rightColId);
            var navList = document.getElementById(navId);
            if (!rightCol || !navList) return;

            var h3List = Array.from(rightCol.querySelectorAll('h3'));
            if (h3List.length === 0) return;

            var renderHost = rightCol.querySelector('.shiny-html-output') || h3List[0].parentElement;
            if (!renderHost || renderHost.querySelector('.faq-sections-container')) return;

            // Remove duplicate top h1 (already shown in the curved hero banner)
            rightCol.querySelectorAll('h1').forEach(function(h1) { h1.remove(); });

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

            var walker = document.createTreeWalker(renderHost, NodeFilter.SHOW_ELEMENT, null, false);
            var elements = [];
            var node;
            while ((node = walker.nextNode())) {
              var tag = node.tagName.toUpperCase();
              if (tag === 'H2' || tag === 'H3') {
                elements.push(node);
              } else if (tag === 'P' || tag === 'UL' || tag === 'OL' || tag === 'BLOCKQUOTE' || tag === 'PRE') {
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

            navList.innerHTML = '';

            var validCategories = categories.filter(function(c) { return c.count > 0; });
            if (activeCatIndex >= validCategories.length) {
              activeCatIndex = 0;
            }

            function selectCategory(idx) {
              activeCatIndex = idx;
              var targetId = validCategories[idx].id;
              navList.querySelectorAll('.faq-cat-btn').forEach(function(btn, bIdx) {
                btn.classList.toggle('active', bIdx === idx);
              });
              newContainer.querySelectorAll('.faq-category-group').forEach(function(grp) {
                grp.style.display = (grp.dataset.category === targetId) ? '' : 'none';
              });
            }

            validCategories.forEach(function(cat, idx) {
              var li = document.createElement('li');
              var btn = document.createElement('button');
              btn.type = 'button';
              btn.className = 'faq-cat-btn' + (idx === activeCatIndex ? ' active' : '');
              btn.dataset.targetCat = cat.id;
              btn.textContent = cat.title;
              btn.addEventListener('click', function() {
                selectCategory(idx);
              });
              li.appendChild(btn);
              navList.appendChild(li);
            });

            if (validCategories.length > 0) {
              selectCategory(activeCatIndex);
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
            $(document).on('shiny:value', function(e) {
              if (e.target && rightCol.contains(e.target)) {
                setTimeout(buildFaqAccordion, 0);
              }
            });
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