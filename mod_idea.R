library(shiny)
library(shinyWidgets)
library(bslib)
library(bsicons)
library(sass)

library(plotly)

library(reactable)

library(dplyr)
library(tidyr)
library(purrr)

library(lubridate)

library(readr)
library(htmltools)
library(httr)


source("idea_plot.R")
source("indicators_table.R")

# # Define the custom bs_theme No. 1
# light_theme <- bs_theme(
#   version = 5,
#   bootswatch = "litera", 
#   base_font = font_google("Montserrat"),
#   primary = "#406cb4",
#   bg = "#ffffff",
#   fg = "#000",
#   
#   navbar_bg = "#406cb4",
#   navbar_fg = "#ffffff",
#   navbar_dark = TRUE
# )


# fn_custom_theme <- function() {
#   bs_theme(
#     version = 5,
#     bootswatch = "litera",
#     base_font = font_google("Montserrat"),
#     primary = "#406cb4",
#     bg = "#777c86",
#     fg = "#ffffff"
#   ) |>
#     bs_add_variables(
#       "border-bottom-width" = "7px",
#       "border-color" = "$primary",
#       .where = "declarations"
#     ) |>
#     bs_add_rules("
#       .navbar,
#       .navbar-light,
#       .navbar-light .navbar-nav .nav-link,
#       .navbar::after,
#       .navbar-light .navbar-brand,
#       .navbar-expand-lg {
#         box-shadow: none !important;
#         border-bottom: none !important;
#       }
# 
#       .navbar {
#         border-bottom: var(--bs-border-bottom-width) solid var(--bs-border-color) !important;
#       }
#     ")
# }



# Module UI
ideaDashboardUI <- function(id) {
  ns <- NS(id)
  
  tagList(
    # Keep the styled "range pill" for the displayed time range
    tags$style(HTML("
      .range-pill {
        border: 1px solid #d4d7dd;
        border-radius: 999px;
        padding: 4px 10px;
        font-size: 12px;
        background-color: #f6f7f9;
        display: inline-flex;
        align-items: center;
        gap: 6px;
      }
      .range-pill .range-label { color: #61656d; }
      .range-pill .range-date  { color: #406cb4; font-weight: 600; }
    ")),
    
    # value boxes 
    tags$head(
      tags$style(HTML("
 
    .vb-card .card-body { display: flex; }

    .vb-row  { display:flex; align-items:stretch; width:100%; gap:10px; flex:1; }

    /* Icon column: always 25% width, fill full height, center the SVG */
    .vb-icon { flex:0 0 25%; display:flex; align-items:center; justify-content:center; height:100%; }

    /* bsicons stay large and blue, and scale responsively */
    .vb-icon svg {
      width: clamp(44px, 6vw, 68px) !important;
      height: clamp(44px, 6vw, 68px) !important;
      color: #406cb4 !important;     /* bsicons use fill='currentColor' */
      fill: currentColor !important;
      display: inline-block;
    }

    /* Text column: 75%, stack, center vertically; right-align text */
    .vb-text {
      flex: 1 1 75%;
      display: flex;
      flex-direction: column;
      justify-content: center;   
      align-items: flex-end;     /* right-align */
      row-gap: 6px;
      min-width: 0;              /* allow wrapping/truncation if needed */
    }

    .vb-title { margin:0; font-size:12px; font-weight:600; }
    .vb-value { margin:0; font-size:20px; font-weight:700; line-height:1.1; }
    .vb-date  { margin:0; font-size:11px; color:#777; }
  "))
    ),
    

   tags$style(HTML("
    /* shared formatting + text colors for all zone buttons */
    .zone-btn {
      width: 100%;
      text-align: left;
      --bs-btn-border-width: 0;
      --bs-btn-padding-y: .35rem;
      --bs-btn-padding-x: .5rem;
      --bs-btn-font-size: 0.78rem;

      /* TEXT COLORS (global) */
      --bs-btn-color: #000000;       /* normal: black */
      --bs-btn-hover-color: #406cb4; /* hover: gray */
      --bs-btn-active-color: #55595f;/* active/pressed: darker gray */
      --bs-btn-disabled-color: #000000;
    }

    /* custom backgrounds per zone (opacity .5) */
    .zone0 {
      --bs-btn-bg: rgba(90,114,144,.50);
      --bs-btn-hover-bg: rgba(90,114,144,.65);
      --bs-btn-active-bg: rgba(90,114,144,.80);
      --bs-btn-disabled-bg: rgba(90,114,144,.50);
    }
    .zone1 {
      --bs-btn-bg: rgba(168,184,208,.50);
      --bs-btn-hover-bg: rgba(168,184,208,.65);
      --bs-btn-active-bg: rgba(168,184,208,.80);
      --bs-btn-disabled-bg: rgba(168,184,208,.50);
    }
    .zone2 {
      --bs-btn-bg: rgba(200,212,228,.50);
      --bs-btn-hover-bg: rgba(200,212,228,.65);
      --bs-btn-active-bg: rgba(200,212,228,.80);
      --bs-btn-disabled-bg: rgba(200,212,228,.50);
    }
    .zone3 {
      --bs-btn-bg: rgba(226,232,240,.50);
      --bs-btn-hover-bg: rgba(226,232,240,.65);
      --bs-btn-active-bg: rgba(226,232,240,.80);
      --bs-btn-disabled-bg: rgba(226,232,240,.50);
    }

    /* Optional: darker look when toggled on from server (add 'active' class) */
    .zone-btn.active { filter: brightness(0.92); }
  ")),
    
   tags$head(
     tags$style(HTML("
    .popover-link {
      font-size: 13.5px;                 
      color: #000 !important;          
      text-decoration: underline;
      cursor: help;
      transition: color 120ms ease;
    }
    .popover-link .bi {
      color: #000;                  
      margin-left: 4px;
      transition: color 120ms ease;
    }
    /* hover only: turn both text and icon blue; revert when mouse leaves */
    .popover-link:hover {
      color: #406cb4 !important;
    }
    .popover-link:hover .bi {
      color: #406cb4 !important;
    }
  "))
   ),
   
   tags$style(HTML("
    /* Only popovers with this class get wider */
    .popover.pop-wide {
      --bs-popover-max-width: 560px;   /* Bootstrap 5 uses this variable */
      max-width: 560px;                /* for good measure */
    }
    .popover.pop-wide .popover-body { padding: 8px 10px; }
  ")),
   
    layout_sidebar(
      sidebar = sidebar(
        title = tooltip(
          span("IDEA Overview", bs_icon("info-circle-fill")),
          HTML("The index is constructed using principal components analysis (PCA) applied to the 
               rescaled monthly growth rates of seasonally adjusted time series.<br>
               <span style='font-size: 11px;'>See more information about PCA in third panel.</span>")
        ),
        uiOutput(ns("dynamic_date_picker")),
        actionButton(ns("reset_button"), "Reset Filters"),
        br(), br(),
        
        # Sector Legend
        p("15 indicators from the following 6 categories:",
          style = "font-size: 13px; margin-bottom: 6px; font-weight: 500;"),
        div(
          style = "display: flex; flex-wrap: wrap; gap: 10px; margin-bottom: 8px;",
          lapply(
            list(
              c("Manufacturing", "#18324e"),
              c("International Trade", "#406cb4"),
              c("Retail", "#d0c088"),
              c("Wholesale", "#5e9f4b"),
              c("Construction", "#a58bc2"),
              c("Business Formations", "#cc8888")
            ),
            function(pair) {
              div(
                style = "display: flex; align-items: center; gap: 6px; font-size: 12px;",
                div(style = sprintf(
                  "width: 12px; height: 12px; background-color: %s; border-radius: 2px;",
                  pair[2]
                )),
                span(pair[1])
              )
            }
          )
        )
      ),
      
      # Main content
      layout_columns(
        col_widths = c(12),
        gap = "8px",   # tighten vertical space between card rows
        
        # Title Card
        card(
          class = "mb-1",
          card_body(
            class = "py-2 px-3",
            div(
              style = "display: flex; align-items: center; justify-content: space-between; gap: 15px; flex-wrap: wrap;",
              h4("Index of Economic Activity", style = "margin: 0;"),
              p(
                "The U.S. Census Bureau Index of Economic Activity (IDEA) is a compilation of 15 of the Census Bureau’s primary monthly economic data series, 
                 constructing a single time series that reflects variation over time. The index reflects whether economic activity is normal or abnormal, 
                 in comparison to historical data.",
                style = "margin: 0; font-size: 15px; flex-grow: 1;"
              )
            )
          )
        ),
        
        # Value Boxes Row (in Cards)
        layout_columns(
          col_widths = c(4, 4, 4),
          gap = "8px",
          
          # Current Month Index
          card(
            class = "mb-1 vb-card",       
            card_body(
              class = "py-2 px-3",
              div(class = "vb-row",
                  div(class = "vb-icon", bs_icon("calendar-check")),
                  div(class = "vb-text",
                      p("Current Month Index", class = "vb-title"),
                      textOutput(ns("current_value"), container = function(...) tags$div(class = "vb-value", ...)),
                      textOutput(ns("current_month_label"), container = function(...) tags$div(class = "vb-date",  ...))
                  )
              )
            )
          ),
          
          # Previous Month Index
          card(
            class = "mb-1 vb-card", 
            style = "min-height: 96px;",
            card_body(
              class = "py-2 px-3",
              div(
                class = "vb-row",
                # left: icon
                div(class = "vb-icon", bs_icon("clock-history")),
                # right: stacked text (centered, two rows)
                div(
                  class = "vb-text",
                  p("Previous Month Index", class = "vb-title"),
                  textOutput(ns("previous_value"),
                             container = function(...) div(class = "vb-value", ...)),
                  textOutput(ns("previous_month_label"),
                             container = function(...) div(class = "vb-date",  ...))
                )
              )
            )
          ),
          
          # Most % Change (Top Contributor)
          card(
            class = "mb-1",
            style = "min-height: 96px;",
            card_body(
              class = "py-2 px-3",
              div(
                class = "vb-row",

                div(class = "vb-icon", bs_icon("star-fill")),
                
                div(
                  class = "vb-text",
                  p("Most Percent Change Indicators for Current Month", class = "vb-title"),
                  uiOutput(ns("most_change_ui"))   
                )
              )
            )
          )
          
        ),
        
        # Plot + Zone Buttons in Card
        card(
          class = "mb-1",
          card_header(
            class = "py-2 px-3",
            div(
              style = "display:flex; justify-content:space-between; align-items:center; width:100%;",
              span("IDEA Index with Deviation Bands")
            )
          ),
          card_body(
            class = "py-1 px-2",
            
            # Top row: displayed range (left) + tooltip (right)
            div(
              class = "d-flex justify-content-between align-items-center",
              style = "margin:0 0 2px 0; line-height:1.1;",
              uiOutput(ns("visible_range_html")),
              
              div(
                tooltip(
                  # Trigger (underlined text + icon on the RIGHT)
                  span(
                    style = "display:inline-flex; align-items:center; gap:6px; cursor:help; font-size:13.5px;",
                    span("Understanding the Shaded Bands", style = "text-decoration: underline;"),
                    bs_icon("info-circle-fill", width = 14, height = 14, style = "color:#406cb4;")
                  ),
                  # Content
                  HTML("
                  <div style='max-width:360px'> 
                    <strong>How to read the shaded bands?</strong><br> 
                    The centerline shows the long-run average (0). Bands show distance from that average in standard deviations (σ): 
                    <ul style='margin:6px 0 8px 18px;'> 
                      <li><b>Dark blue</b>: within ±1σ (typical range)</li>
                      <li><b>Medium blue</b>: between 1–2σ</li>
                      <li><b>Light blue</b>: between 2–3σ</li>
                      <li><b>Very light blue</b>: beyond ±3σ (unusual)</li>
                   </ul>

                   <strong>Signals of unusual movement</strong>
                   <ul style='margin:6px 0 0 18px;'>
                     <li>A single point <b>outside the control limits</b> (very light blue)</li>
                     <li><b>2 of 3</b> consecutive points on the same side of the centerline and beyond <b>±2σ</b> (second-lightest blue)</li>
                     <li><b>4 of 5</b> consecutive points on the same side and beyond <b>±1σ</b> (third-lightest blue)</li>
                     <li><b>8 in a row</b> on the same side of the centerline (any blue band)</li>
                     <li>A clear, non-random pattern (e.g., steady up or down trend)</li>
                   </ul>

                   <div style='margin-top:8px;'>
                     <span style='font-size:16px; font-weight:700; font-style:italic; letter-spacing:0; word-spacing:0; line-height:1.15; display:inline-block;'>
                       Click each box to highlight the corresponding index points.
                     </span>
                   </div>
                </div> "),
               placement = "top"
                )
                
             )
            ),
            
            # Plot and buttons
            layout_columns(
              col_widths = c(10, 2),
              gap = "6px",
              div(
                plotlyOutput(ns("plotly_idea"), height = "420px")
              ),
              div(
                class = "d-flex flex-column",
                style = "gap:6px;",
                
                actionButton(
                  ns("zone0"),
                  class = "btn btn-primary zone-btn zone0",
                  label = tagList(
                    div(style="display:flex; align-items:center; gap:8px;",
                        # tiny legend mark
                        htmltools::HTML("<svg width='22' height='10' viewBox='0 0 22 10'><line x1='1' y1='5' x2='21' y2='5' stroke='#FF5733' stroke-width='2' stroke-dasharray='4,3' /></svg>"),
                        span("Within ±1σ of the mean", style="font-weight:600;")
                    ),
                    tags$small("Expected range of normal variation.", style="font-size:10px; opacity:.9; display:block; margin-top:2px;")
                  )
                ),
                
                actionButton(
                  ns("zone1"),
                  class = "btn btn-primary zone-btn zone1",
                  label = tagList(
                    div(style="display:flex; align-items:center; gap:8px;",
                        htmltools::HTML("<svg width='16' height='16' viewBox='0 0 16 16'><circle cx='8' cy='8' r='4.5' fill='orange' stroke='black' stroke-width='0.8'/></svg>"),
                        span("1–2σ from the mean", style="font-weight:600;")
                    ),
                    tags$small("May hint at an emerging shift.", style="font-size:10px; opacity:.9; display:block; margin-top:2px;")
                  )
                ),
                
                actionButton(
                  ns("zone2"),
                  class = "btn btn-primary zone-btn zone2",
                  label = tagList(
                    div(style="display:flex; align-items:center; gap:8px;",
                        htmltools::HTML("<svg width='16' height='16' viewBox='0 0 16 16'><polygon points='8,1 15,8 8,15 1,8' fill='orange' stroke='black' stroke-width='0.8'/></svg>"),
                        span("2–3σ from the mean", style="font-weight:600;")
                    ),
                    tags$small("Potential instability—worth investigating.", style="font-size:10px; opacity:.9; display:block; margin-top:2px;")
                  )
                ),
                
                actionButton(
                  ns("zone3"),
                  class = "btn btn-primary zone-btn zone3",
                  label = tagList(
                    div(style="display:flex; align-items:center; gap:8px;",
                        htmltools::HTML("<svg width='16' height='16' viewBox='0 0 16 16'><line x1='3' y1='3' x2='13' y2='13' stroke='orange' stroke-width='2'/><line x1='13' y1='3' x2='3' y2='13' stroke='orange' stroke-width='2'/></svg>"),
                        span("Beyond ±3σ", style="font-weight:600;")
                    ),
                    tags$small("Unusual signal—likely unstable/disrupted.", style="font-size:10px; opacity:.9; display:block; margin-top:2px;")
                  )
                )
                
              )
              
              
            )
          ),
          div(
            "σ = standard deviation; the IDEA index has mean 0 and standard deviation 1",
            style = "text-align:right; font-size:0.8em; opacity:0.7; margin-top:6px;"
          )
        ),
        
        # Monthly Table Card
        card(
          class = "mb-1",
          card_header(
            class = "py-1 px-2",
            div(
              style = "display:flex; justify-content:space-between; align-items:center; width:100%; gap:8px;",
              span("Monthly Percent Change of 15 Economic Indicators")
            )
          ),
          card_body(
            class = "pt-1 pb-2 px-2",
            div(
              style = "display:flex; justify-content:space-between; align-items:center; margin: 2px 0 6px 0;",
              
              # popover trigger text
              bslib::popover(
                tags$span(
                  "What is causing movement in the index?",
                  bsicons::bs_icon("info-circle-fill", class = "ms-1"),
                  class = "popover-link"  # keep your hover styling
                ),
                # Popover body (unnamed args)
                div(
                  style = "font-size:12px; margin-bottom:6px; line-height:1.35;",
                  tags$b("How we decide which rows to highlight?"), tags$br(),
                  HTML("We compute a <b>Contribution Score</b> for each indicator:<br>
         <code>Contribution Score = PCA Weight × Monthly % Change</code> (monthly % change in decimal)."),
                  tags$br(), tags$br(),
                  tags$b("Why the 0.02 threshold?"), tags$br(),
                  HTML("The histogram of <i>|Contribution Score|</i> across all months/indicators shows most values are <b>&lt; 0.02</b>.
         Using <b>0.02</b> flags only unusually large contributions—the ones most likely driving the index."),
                  tags$br(), tags$br(),
                  tags$b("Matching-sign rule"), tags$br(),
                  HTML("We highlight a row only if its contribution is in the <b>same direction</b> as the IDEA for that month
         (positive when IDEA > 0, negative when IDEA < 0)."),
                  tags$br(), tags$br(),
                  tags$b("Highlight rule (summary)"),
                  tags$ul(
                    tags$li(HTML("<code>|Contribution Score| ≥ 0.02</code>")),
                    tags$li("Contribution sign matches the IDEA."),
                    tags$li("Rows that pass are shaded with their sector’s color.")
                  )
                ),
                plotOutput(ns("contrib_hist_static"), height = "180px", width = "100%"),
                div("Distribution of |Contribution Score| across full sample.", 
                    style = "font-size:11px; color:#555; margin-top:2px;"),
                placement = "top",
                options = list(
                  customClass = "pop-wide",  # <-- this attaches the class to the POPOVER
                  container   = "body"       # helps prevent clipping in overflow areas
                )
              ),
              
              # RIGHT: dynamic date text
              uiOutput(ns("table_month_display"))
            ),
            
            # Table
            div(style = "margin-top:0;", reactableOutput(ns("monthly_table"))),
            
              div(
    "NA = data not released yet",
    style = "text-align:right; font-size:0.8em; opacity:0.7; margin-top:6px;"
  )
          )
          
        )
        
        #############
        
      )
    )
  )
}




# Module Server
ideaDashboardServer <- function(id) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns  # ensure namespacing works for source tracking
    
    rv <- reactiveValues(
      markers = NULL,
      reset_trigger = 0,
      active_zones = list(zone0 = FALSE, zone1 = FALSE, zone2 = FALSE, zone3 = FALSE),
      star_trace_index = NULL
    )
    
    # initialize visible range text (start, end) to full
    rv$visible_range <- c(as.Date(original_xrange[1]), as.Date(original_xrange[2]))
    rv$is_clamping   <- FALSE 
    
    
    ###################
    ## Date Picker (Month and Year)
    output$dynamic_date_picker <- renderUI({
      min_date <- format(min(index_df$date), "%Y-%m")
      max_date <- format(max(index_df$date), "%Y-%m")
      default_date <- max_date
      
      airMonthpickerInput(
        inputId = ns("date_select"),
        label = "Select Month and Year:",
        value = default_date,
        view = "months",
        minView = "months",
        dateFormat = "yyyy-MM",
        minDate = min_date,
        maxDate = max_date
      )
    })
    #####################
    
    
    valid_dates <- seq(as.Date("2004-01-01"), as.Date("2025-12-01"), by = "month")
    formatted_choices <- format(valid_dates, "%Y-%m")
    
    
    #####################
    ## IDEA time series plot
    output$plotly_idea = renderPlotly({
      rv$reset_trigger
      p <- fig %>%
        event_register("plotly_relayout")
      
      # Add source ID to fig
      p$x$source <- ns("idea_plot")
      
      if (!is.null(rv$markers)) {
        for (trace in rv$markers) {
          p <- add_trace(p, inherit = FALSE, x = trace$x, y = trace$y,
                         type = trace$type, mode = trace$mode,
                         marker = trace$marker, line = trace$line,
                         name = trace$name, showlegend = trace$showlegend)
        }
      }
      
      plotly::config(p, scrollZoom = TRUE)
    })
    ################
    
    # Clamp on ANY relayout (zoom, pan, range-slider, autorange)
    observeEvent(event_data("plotly_relayout", source = ns("idea_plot")), ignoreInit = TRUE, {
      if (isTRUE(rv$is_clamping)) return()  # prevent feedback loop
      
      ed  <- event_data("plotly_relayout", source = ns("idea_plot"))
      rng <- NULL
      
      # Plotly can send x range in a few shapes:
      if (!is.null(ed[["xaxis.range[0]"]]) && !is.null(ed[["xaxis.range[1]"]])) {
        rng <- as.Date(c(ed[["xaxis.range[0]"]], ed[["xaxis.range[1]"]]))
      } else if (!is.null(ed[["xaxis.range"]]) && length(ed[["xaxis.range"]]) == 2) {
        rng <- as.Date(ed[["xaxis.range"]])
      } else if (!is.null(ed[["xaxis.autorange"]]) && isTRUE(ed[["xaxis.autorange"]])) {
        # autorange → set to full domain
        rng <- c(as.Date(original_xrange[1]), as.Date(original_xrange[2]))
      }
      
      if (is.null(rng)) return()
      
      # Clamp to data domain
      xmin <- as.Date(original_xrange[1]); xmax <- as.Date(original_xrange[2])
      clamped <- c(max(rng[1], xmin), min(rng[2], xmax))
      
      # Always update the label state to the clamped value
      rv$visible_range <- clamped
      
      # If user tried to go beyond bounds, snap back with a relayout
      if (!identical(clamped, rng)) {
        rv$is_clamping <- TRUE
        plotlyProxy("plotly_idea", session) %>%
          plotlyProxyInvoke("relayout", list(
            "xaxis.range[0]" = as.character(clamped[1]),
            "xaxis.range[1]" = as.character(clamped[2])
          ))
        # release the guard after the client flushes
        session$onFlushed(function() { rv$is_clamping <- FALSE }, once = TRUE)
      }
    })
    
    
    
    #################
    ## IDEA plot displayed time range
    output$visible_range_html <- renderUI({
      rng <- rv$visible_range
      htmltools::HTML(sprintf(
        "<div class='range-pill'>
       <span class='range-label'>Showing:</span>
       <span class='range-date'>%s</span>
       <span class='range-label'>to</span>
       <span class='range-date'>%s</span>
     </div>",
        format(rng[1], "%B %Y"),
        format(rng[2], "%B %Y")
      ))
    })
    
    #################
    
    
    #################
    ## Reset Button
    observeEvent(input$reset_button, {
      rv$markers <- list()
      rv$marker <- NULL
      rv$active_zones <- list(zone0 = FALSE, zone1 = FALSE, zone2 = FALSE, zone3 = FALSE)
      rv$reset_trigger <- rv$reset_trigger + 1
      
      plotlyProxy("plotly_idea", session) %>%
        plotlyProxyInvoke("relayout", list(
          "xaxis.range[0]" = as.character(original_xrange[1]),
          "xaxis.range[1]" = as.character(original_xrange[2]),
          "yaxis.range[0]" = original_yrange[1],
          "yaxis.range[1]" = original_yrange[2]
        ))
      
      # keep the label in sync with full range
      rv$visible_range <- c(as.Date(original_xrange[1]), as.Date(original_xrange[2]))
      
      updateSelectInput(session, "date_select", selected = format(as.Date("2025-05-01"), "%Y-%m"))
    })
    
    ####################
    
    observeEvent(input$date_select, {
      selected_date <- as.Date(paste0(input$date_select, "-01"))
      if (is.na(selected_date)) return(NULL)
      
      point <- index_df %>% filter(date == selected_date)
      if (nrow(point) == 0) return(NULL)
      
      if (!is.null(rv$star_trace_index)) {
        plotlyProxy("plotly_idea", session) %>%
          plotlyProxyInvoke("deleteTraces", list(rv$star_trace_index))
        rv$star_trace_index <- NULL
      }
      
      plotlyProxy("plotly_idea", session) %>%
        plotlyProxyInvoke("addTraces", list(
          list(x = list(point$date), y = list(point$idea), type = "scatter", mode = "markers",
               marker = list(size = 10, color = "#5e9f4b", symbol = "star", line = list(width = 1, color = "black")),
               name = "Selected Marker", showlegend = FALSE)
        )) %>%
        plotlyProxyInvoke("relayout", list(
          annotations = list(list(x = point$date, y = point$idea, xref = "x", yref = "y",
                                  showarrow = TRUE, arrowcolor = "rgba(110, 200, 110, 0.8)",
                                  arrowhead = 4, arrowsize = 1, ax = 35, ay = -55,
                                  bgcolor = "rgba(110, 200, 110, 0.65)",
                                  font = list(color = "white", size = 11), align = "center", borderpad = 4,
                                  text = paste0("<span style='font-size:11px;'>", format(point$date, "%b %Y"),
                                                "</span><br><b>Index:</b> ", sprintf("<b>%.3f</b>", point$idea))
          ))
        ))
      
      isolate({
        trace_count <- 1 + if (!is.null(rv$markers)) length(rv$markers) else 0
        rv$star_trace_index <- trace_count
      })
    })
    
    
    snap_full_range <- function() {
      full <- c(as.Date(original_xrange[1]), as.Date(original_xrange[2]))
      rv$is_clamping <- TRUE
      plotlyProxy("plotly_idea", session) %>%
        plotlyProxyInvoke("relayout", list(
          "xaxis.range[0]" = as.character(full[1]),
          "xaxis.range[1]" = as.character(full[2])
        ))
      rv$visible_range <- full
      session$onFlushed(function() rv$is_clamping <- FALSE, once = TRUE)
    }
    
    observeEvent(input$zone0, {
      zone_id <- "zone0"
      name_label <- "+/- 1"
      if (rv$active_zones[[zone_id]]) {
        rv$markers <- rv$markers[!sapply(rv$markers, function(m) m$name == name_label)]
        rv$active_zones[[zone_id]] <- FALSE
      } else {
        xvals <- seq(original_xrange[1], original_xrange[2], by = "1 month")
        rv$markers <- append(rv$markers, list(
          list(x = xvals, y = rep(1, length(xvals)), type = "scatter", mode = "lines",
               line = list(dash = "dash", color = "#FF5733"), name = name_label,
               showlegend = TRUE, visible = "legendonly"),
          list(x = xvals, y = rep(-1, length(xvals)), type = "scatter", mode = "lines",
               line = list(dash = "dash", color = "#FF5733"), name = name_label,
               showlegend = FALSE, visible = "legendonly")
        ))
        rv$active_zones[[zone_id]] <- TRUE
      }
      
      # Always snap back to full range
      snap_full_range()
    })

    
    
    toggle_zone <- function(zone_id, filter_expr, marker_symbol, name_label) {
      if (rv$active_zones[[zone_id]]) {
        rv$markers <- rv$markers[!sapply(rv$markers, function(m) m$name == name_label)]
        rv$active_zones[[zone_id]] <- FALSE
      } else {
        filtered <- index_df %>% filter(!!rlang::parse_expr(filter_expr))
        rv$markers <- append(rv$markers, list(list(
          x = filtered$date,
          y = filtered$idea,
          type = "scatter",
          mode = "markers",
          marker = list(size = 8, color = "orange", symbol = marker_symbol,
                        line = list(width = 0.8, color = "black")),
          name = name_label,
          showlegend = TRUE
        )))
        rv$active_zones[[zone_id]] <- TRUE
      }
      # Always snap back to full range
      snap_full_range()
    }
    
    observeEvent(input$zone1, {
      toggle_zone("zone1", "(idea >= 1 & idea < 2) | (idea <= -1 & idea > -2)", "circle", "Mild")
      
    })
    
    observeEvent(input$zone2, {
      toggle_zone("zone2", "(idea >= 2 & idea < 3) | (idea <= -2 & idea > -3)", "diamond", "Moderate")
    })
    
    observeEvent(input$zone3, {
      toggle_zone("zone3", "idea >= 3 | idea <= -3", "x", "Severe")
    })
    
    #####################
    # Table displayed dynamic date text
    output$table_month_display <- renderUI({
      req(input$date_select)
      selected_date <- as.Date(paste0(input$date_select, "-01"))
      htmltools::HTML(sprintf(
        "<div class='range-pill'>
       <span class='range-label'>Showing data for:</span>
       <span class='range-date'>%s</span>
     </div>",
        format(selected_date, "%B %Y")
      ))
    })
    
    ######################
    
    ###################
    ## Monthly percent change table
    output$monthly_table <- renderReactable({
      sel <- input$date_select
      
      # Treat NULL, "", and NA as empty/invalid
      if (is.null(sel) || !nzchar(sel) || is.na(sel)) {
        return(reactable(data.frame(Warning = "Invalid or empty month selection.")))
      }
      
      # Safely parse "YYYY-MM" -> Date; bail if bad
      selected_date <- suppressWarnings(as.Date(paste0(sel, "-01")))
      if (is.na(selected_date)) {
        return(reactable(data.frame(Warning = "Invalid month format. Please pick a month.")))
      }
      
      selected_month_str <- format(selected_date, "%Y-%m")
      selected_year <- as.integer(format(selected_date, "%Y"))
      selected_month <- format(selected_date, "%B")
      
      # Range check
      min_available <- format(min(index_df$date), "%Y-%m")
      max_available <- format(max(index_df$date), "%Y-%m")
      if (selected_month_str < min_available || selected_month_str > max_available) {
        return(reactable(data.frame(
          Warning = paste0(
            "Selected date is outside available range (", min_available, " to ", max_available, ")."
          )
        )))
      }
      
      # 3) IDEA value for styling (may be NA if missing)
      iv_val <- index_df %>%
        dplyr::filter(date == selected_date) %>%
        dplyr::pull(idea)
      iv_val <- if (length(iv_val) == 0) NA_real_ else iv_val[1]
      
      # 4) Build table (allow NAs to flow through)
      selected_year  <- as.integer(format(selected_date, "%Y"))
      selected_month <- format(selected_date, "%B")
      
      df <- generate_summary_table(
        input_data       = indicator_input_df,
        year             = selected_year,
        month            = selected_month,
        unique_series_map = unique_series_map,
        pca_weights       = pca_weights
      )
      
      # 5) Render table (show "NA" for missing)
      reactable(
        dplyr::select(df, -dplyr::any_of(c("Sector", "Unit"))),
        defaultColDef = colDef(na = "NA"),
        columns = list(
          Series = colDef(name = "Series", minWidth = 120),
          `Month-to-Month % Change` = colDef(
            name = "Month-to-Month % Change", align = "right", maxWidth = 120, na = "NA"
          ),
          `PCA Weight` = colDef(
            header = htmltools::tags$div(
              style = "display: inline-flex; align-items: center;",
              "PCA Weights",
              htmltools::tags$span(
                "ℹ️",
                style = "margin-left: 5px; font-size: 13px; cursor: pointer;",
                title = paste(
                  "PCA Weight represents the contribution strength of each indicator to the overall index.",
                  "",
                  "• Magnitude: A higher absolute value means the indicator contributes more strongly to the index.",
                  "• Sign:",
                  "   – Positive weight → higher value of the indicator increases the index",
                  "   – Negative weight → higher value of the indicator lowers the index",
                  "",
                  "Note: In the IDEA dataset, all PCA weights are positive.",
                  "This is likely because most indicators are procyclical—they tend to rise in expansions and fall in recessions.",
                  "Therefore, the first principal component naturally becomes a growth index, and all weights reflect that shared trend.",
                  sep = "\n"
                )
              )
            ),
            align = "right",
            maxWidth = 120,
            na = "NA"
          ),
          ContributionScore = colDef(
            header = htmltools::tags$div(
              style = "display: inline-flex; align-items: center;",
              "Contribution Score",
              htmltools::tags$span(
                "ℹ️",
                style = "margin-left: 5px; font-size: 13px; cursor: pointer;",
                title = paste(
                  "Contribution Score = PCA Weight × Monthly % Change",
                  "",
                  "• Measures how much each indicator drives index movement",
                  "• Positive → pushes index up, Negative → pulls down",
                  "• Larger magnitude = stronger influence",
                  sep = "\n"
                )
              )
            ),
            align = "right",
            maxWidth = 140,
            na = "NA"
          )
        ),
        striped = TRUE,
        highlight = TRUE,
        pagination = FALSE,
        compact = TRUE,
        style = list(fontSize = "14px", padding = "4px"),
        
        # 6) Safe row styling (treat NA as FALSE)
        rowStyle = function(index) {
          score <- df$ContributionScore[index]
          sector <- df$Sector[index]
          sector_color <- sector_colors[[sector]]
          
          meets <- !is.na(score) && !is.na(iv_val) &&
            sign(score) == sign(iv_val) && abs(score) >= 0.02
          
          if (meets) {
            list(
              fontWeight = 700,
              borderLeft = sprintf("4px solid %s", sector_color),
              background = "transparent"  # preserve reactable's striping
            )
          } else {
            NULL
          }
        }
        
      )
    })
    
    
    #######################
    
    #########################
    ### Value boxes
    ### 1. Current Index (latest)
    output$current_value <- renderText({
      latest <- index_df %>% arrange(desc(date)) %>% slice(1)
      sprintf("%.3f", latest$idea)
    })
    
    output$current_month_label <- renderText({
      latest <- index_df %>% arrange(desc(date)) %>% slice(1)
      paste0("Latest Available: ", format(latest$date, "%B %Y"))
    })
    
    ### 2. Previous Month Index (one month before latest)
    # Previous Month Index (one month before latest)
    output$previous_value <- renderText({
      latest_date <- index_df %>% arrange(desc(date)) %>% slice(1) %>% pull(date)
      prev_month  <- latest_date %m-% months(1)
      
      value <- index_df %>% filter(date == prev_month) %>% pull(idea)
      if (length(value) == 0 || is.na(value)) return("N/A")
      sprintf("%.3f", value)
    })
    
    output$previous_month_label <- renderText({
      latest_date <- index_df %>% arrange(desc(date)) %>% slice(1) %>% pull(date)
      prev_month  <- latest_date %m-% months(1)
      paste0("Previous Month: ", format(prev_month, "%B %Y"))
    })
    
    
    ### 3. Most % change indicator
    output$most_change_ui <- renderUI({
      # latest year/month
      latest_date  <- index_df %>% arrange(desc(date)) %>% slice(1) %>% pull(date)
      latest_year  <- as.integer(format(latest_date, "%Y"))
      latest_month <- format(latest_date, "%B")
      
      # summary table for latest month
      summary_df <- generate_summary_table(
        input_data = indicator_input_df,
        year = latest_year,
        month = latest_month,
        unique_series_map = unique_series_map,
        pca_weights = pca_weights
      )
      
      # pick the series with the largest absolute % change
      top_row <- summary_df %>% arrange(desc(abs(`Month-to-Month % Change`))) %>% slice(1)
      if (nrow(top_row) == 0) {
        return(div(class = "vb-sub", "No data"))
      }
      
      series_name <- top_row$Series[[1]]
      unit_txt    <- if (!is.null(top_row$Unit) && !is.na(top_row$Unit[[1]]) && nzchar(top_row$Unit[[1]]))
        paste0(" (", top_row$Unit[[1]], ")") else ""
      pct         <- as.numeric(top_row$`Month-to-Month % Change`[[1]])
      
      # arrow + class by sign
      if (is.na(pct) || pct == 0) {
        arrow <- "\u2500"  # ▬
        cls   <- "pct-flat"
      } else if (pct > 0) {
        arrow <- "\u25B2"  # ▲
        cls   <- "pct-up"
      } else {
        arrow <- "\u25BC"  # ▼
        cls   <- "pct-down"
      }
      
      tagList(
        # Row 2: Series (no unit)
        div(class = "vb-sub", series_name),
        # Row 3: ▲/▼ + percent (big)
        div(class = paste("vb-kpi", cls),
            tags$span(class = "pct-arrow", arrow),
            tags$span(class = "pct-value", sprintf("%.2f%%", pct))
        )
      )
    })
    ########################
    # ggplot histogram 'contrib_hist' 
    output$contrib_hist_static <- renderPlot({
      req(contrib_hist)   # make sure contrib_hist exists (ggplot object)
      contrib_hist
    })
    
    

    
    ########################
    
  })
}


