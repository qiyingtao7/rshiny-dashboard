## IDEA EXTERNAL DASHBOARD ##

library(shiny)
library(plotly)
library(bslib)
library(bsicons)

#`fig`, `original_xrange`, `original_yrange` are preloaded from idea_plot.R

source("external_plot_calls.R")
source("mod_idea.R")
demographic_filters <- get_demographic_filters()

library(shiny)
library(plotly)
library(bslib)

# Color Theme ----
custom_theme <- bs_theme(
  version = 5,
  base_font = font_google("Montserrat")
)

# UI ----
ui = navbarPage(
  tags$head(
  tags$style(HTML("
    @import url('https://fonts.googleapis.com/css2?family=Montserrat:ital,wght@0,100..900;1,100..900&display=swap');
  body,
  html{background-color: #eeeff0 !important;}
  .navbar {background-color: #406cb4 !important;}
  .navbar-brand {font-family: 'Montserrat', sans-serif;
                font-weight: 700; /* Bold */}
  .navbar-nav > li > a {font-family: 'Montserrat', sans-serif;
                        font-weight: 700;}
  .tooltip-inner {max-width: 400px !important;
                  line-height: 1.2 !important;
                  text-align: justify;
                  background-color: #777c86;}"))
  ),
  title =   "IDEA External Dashboard",
  theme = custom_theme, # For font
  collapsible = FALSE,    # Ensures tabs are always visible
  inverse = FALSE,
  tabPanel("IDEA Plot", ideaDashboardUI("idea")),
  
  # External Dataset Panel ----
  tabPanel("View External Data",
           fillable = FALSE,
           fluidPage(
             card(
               style = "margin-bottom: 10px;",
             div(
               style = "display: flex; align-items: center; justify-content: space-between; gap: 15px; flex-wrap: wrap;",
               h4("External Datasets", style = "margin: 0;"),
               p("Since the IDEA is constructed solely using Census Bureau data, external datasets are used to create a more comprehensive picture of economic activity—providing further insight on consumer sentiment, behavior, and the labor market.",
                 style = "margin: 0; font-size: 15px; flex-grow: 1;")
             )
             ),
             fluidRow(
               column(6,
                      dateRangeInput(
                        inputId = "dateRange",
                        label = tags$b("Select date range (yyyy-mm-dd)"),
                        start = "2004-08-01", end = Sys.Date()
                      )
               ),
               column(6,
                      div(
                        style = "text-align:right;",
                        span(
                          tags$b("Help"),
                          tooltip(
                            bs_icon("question-circle-fill"),
                            placement = "right",
                            "Click and drag on each plot to zoom. Hover to access the menu bar on the top right of each plot.",
                            br(),
                            br(),
                            "View the Additional Information page to learn more about sources, key terms, and explanations."
                          ),
                          style = "cursor:help;"
                        )
                      )
               )
             ),
             
             div(
               tags$i("Note: Shaded bars indicate US recession periods."),
               style = "margin-bottom:10px;"
             ),
             layout_column_wrap(
               width = 1/2, gap = "10px",
               card(
                 style = "height: 330px !important;",
                 card_header(
                   div(
                     style = "display: flex; justify-content: space-between; align-items: center; width: 100%;",
                     span("Inflation Expectations"),
                     span(
                       tooltip(
                         bs_icon("info-circle-fill"),
                         placement = "right",
                         "Data collected by the University of Michigan Survey of Consumers measures the inflation rate expected by consumer within the next year."
                       )
                     )
                   )
                 ),
                 plotlyOutput("infPlot")
               ),
               card(
                 style = "height: 330px !important;",
                 card_header(
                   div(
                     style = "display: flex; justify-content: space-between; align-items: center; width: 100%;",
                     span("Perceived Credit Risk: Corporate BAA Bond and 10-Year Treasury Spread"),
                     span(
                       tooltip(
                         bs_icon("info-circle-fill"),
                         placement = "right",
                         "BAA Corporate Bond refers to Moody's rating of an average, investment-grade corporate bond.",
                         br(),
                         br(),
                         "10-Year Treasury, Constant Maturity refers to the average yield of a Treasury bond at a constant of 10 years until maturity."
                       )
                     )
                   )
                 ),
                 div(
                   style = "margin-bottom: -35px;",
                   checkboxInput(
                     inputId = "y",
                     label = "View credit spread line",
                     value = TRUE
                   )),
                 div(
                   div(plotlyOutput("creditPlot", height = "200px"), style = "margin-bottom: 5px;"),
                   tags$p( "Note: Credit spread data is updated on a daily basis.",
                           style = "margin-top: 0px; margin-bottom: 0px; font-size: 13px;"
                   )
                 )
               )
             ),
             layout_column_wrap(
               width = 1, gap = "10px",
               card(
                 card_header(
                   div(
                     style = "display: flex; justify-content: space-between; align-items: center; width: 100%;",
                     span("Civilian Unemployment Rate"),
                     span(
                       tooltip(
                         bs_icon("question-circle-fill"),
                         placement = "right",
                         "Select filters below to view the unemployment rate of certain demographics. Click the lines next to the plot to select which groups to visualize."
                       )
                     )
                   )
                 ),
                 div(style = "margin-bottom: -30px;",
                     selectInput(
                       inputId = "unemprte_filter",
                       label = "Select demographic filter:",
                       choices = c(names(demographic_filters)),
                     )
                 ),
                 div(
                   style = "margin-bottom: 0px; overflow-y: visible;",
                   div(plotlyOutput("unemprtePlot", height = "210px"), style = "margin-bottom: 5px;"),
                   div(uiOutput("eduLevelNote"))
                 )
               )
             ),
             layout_columns(
               col_widths = c(5,7), gap = "10px",
               card(
                 max_height = "380px",
                 card_header(
                   div(
                     style = "display: flex; justify-content: space-between; align-items: center; width: 100%;",
                     span("Real Disposable Income"),
                     span(
                       tooltip(
                         bs_icon("info-circle-fill"),
                         placement = "right",
                         "Real disposable income refers to personal income minus personal taxes, adjusted for inflation."
                       )
                     )
                   )
                 ),
                 plotlyOutput("rdiPlot")
               ),
               card(
                 max_height = "380px",
                 card_header(
                   div(
                     style = "display: flex; justify-content: space-between; align-items: center; width: 100%;",
                     span("Monthly Change in Income Distribution"),
                     span(
                       tooltip(
                         bs_icon("info-circle-fill"),
                         placement = "right",
                         "Personal savings rate is calculated as the percentage of (total savings)/(total disposable income).",
                         br(),
                         br(),
                         "Personal outlays is the sum of personal consumption, interest rate payments, and transfer payments."
                       )
                     )
                   )
                 ),
                 div(
                   style = "display:flex; gap:10px; margin-bottom:5px;",
                   actionButton(inputId = "btn_6m", label = "6m",
                                style = "width:100px; height:30px; padding-bottom:0; padding-top:0;"),
                   actionButton(inputId = "btn_1Yr", label = "1Yr",
                                style = "width:100px; height: 30px; padding-bottom:0; padding-top:0;"),
                   actionButton(inputId = "btn_all", label = "All",
                                style = "width:100px; height: 30px; padding-bottom:0; padding-top:0;")
                 ),
                 plotlyOutput("incomePlot")
               )
             )
           )
  ),
  
  # Additional Information Panel ----
  tabPanel("Additional Information",
           fluidPage(
             fluidRow(
               column(6,
                      div(
                        style = "background-color:#f8f9fa; border:1px solid #dee2e6; padding:20px; border-radius:8px; margin-top:20px;",
                        tags$style(HTML("
                        .accordion-button:hover{cursor: pointer; background-color: #dddfe0 !important;}
                        .accordion-button{background-color: #eeeff0;}
                        .accordion-button:not(.collapsed){background-color: #dddfe0 !important;}
                      ")),
                        h3("IDEA External Dashboard Summary"),
                        p("The IDEA External Dashboard is a complement to the Census Bureau’s Index of Economic Activity (IDEA) Dashboard. The dashboard provides a real-time snapshot of the state of economic activity, while providing further visual accessibility and additional indicators to create a more comprehensive view of the economy."),
                        br(),
                        p("All visualizations are updated to reflect the most recent data available, whether on a monthly or daily basis. Note, however, that some datasets have a one-month update lag by the request of its source."),
                        br(),
                        h3("Sources"),
                        p("All data is sourced using APIs (Application Programming Interface) from the Census Bureau, Bureau of Labor Statistics (BLS) and Federal Reserve Economic Data (FRED). See below for specific information about data sources."),
                        accordion_panel(title = "⇵ View sources",
                                        card(
                                          h4("Census Bureau Economic Indicators"),
                                          p("Census Bureau, Economic Indicators (Time Series: various years – present), retrieved from Census Bureau API; ",
                                            a(href = "https://www.census.gov/data/developers/data-sets/economic-indicators.html", "https://www.census.gov/data/developers/data-sets/economic-indicators.html")),
                                          p("Census Bureau, Weights.csv, retrieved from Census Bureau Index of Economic Activity; ",
                                            a(href = "https://www.census.gov/econ_index/Weights.csv", "https://www.census.gov/econ_index/Weights.csv")),
                                          h4("FRED External Data"),
                                          p("Moody’s, Moody's Seasoned Baa Corporate Bond Yield [DBAA], retrieved from FRED, Federal Reserve Bank of St. Louis; ",
                                            a(href = "https://fred.stlouisfed.org/series/DBAA", "https://fred.stlouisfed.org/series/DBAA")),
                                          p("Board of Governors of the Federal Reserve System (US), Market Yield on U.S. Treasury Securities at 10-Year Constant Maturity, Quoted on an Investment Basis [DGS10], retrieved from FRED, Federal Reserve Bank of St. Louis; ",
                                            a(href = "https://fred.stlouisfed.org/series/DGS10", "https://fred.stlouisfed.org/series/DGS10")),
                                          p("University of Michigan, University of Michigan: Inflation Expectation [MICH], retrieved from FRED, Federal Reserve Bank of St. Louis; ",
                                            a(href = "https://fred.stlouisfed.org/series/MICH", "https://fred.stlouisfed.org/series/MICH")),
                                          p("U.S. Bureau of Economic Analysis, Real Disposable Personal Income [DSPIC96], retrieved from FRED, Federal Reserve Bank of St. Louis; ",
                                            a(href = "https://fred.stlouisfed.org/series/DSPIC96", "https://fred.stlouisfed.org/series/DSPIC96")),
                                          p("U.S. Bureau of Economic Analysis, Personal outlays [A068RC1], retrieved from FRED, Federal Reserve Bank of St. Louis; ",
                                            a(href = "https://fred.stlouisfed.org/series/A068RC1", "https://fred.stlouisfed.org/series/A068RC1")),
                                          p("U.S. Bureau of Economic Analysis, Personal Saving Rate [PSAVERT], retrieved from FRED, Federal Reserve Bank of St. Louis; ",
                                            a(href = "https://fred.stlouisfed.org/series/PSAVERT", "https://fred.stlouisfed.org/series/PSAVERT")),
                                          h4("BLS External Data"),
                                          p("Bureau of Labor Statistics, U.S. Department of Labor, Labor Force Statistics from the Current Population Survey, at ",
                                            a(href = "https://data.bls.gov/toppicks?survey=ln", "https://data.bls.gov/toppicks?survey=ln"))
                                        ))
                      ),
               ),
               column(6,
                      div(
                        style = "background-color:#f8f9fa; border:1px solid #dee2e6; padding:20px; border-radius:8px; margin-top:20px;",
                        h3("Key Terms"),
                        p("Click below to view key terms. Terms are listed in order of appearance."),
                        tags$style(HTML("
                        .accordion-button:hover{cursor: pointer; background-color: #dddfe0 !important;}
                        .accordion-button{background-color: #eeeff0;}
                        .accordion-button:not(.collapsed){background-color: #dddfe0 !important;}
                      ")),
                        accordion_panel(title = "⇵ Principal Component Analysis",
                                        card(p("Principal Component Analysis (PCA) is a statistical technique used to reduce the dimensionality of complex datasets while preserving the most important information. It works by transforming a large set of possibly correlated variables into a smaller set of uncorrelated variables called principal components."),
                                             div(
                                               tags$b("How It Works:"),
                                               p("PCA identifies the directions (called components) in which the data varies the most. These principal components are:"),
                                               tags$ol(
                                                 tags$li("Orthogonal (i.e., uncorrelated with each other)"),
                                                 tags$li("Ranked by the amount of variance they capture from the original data")
                                               ),
                                               tags$b("For example:"),
                                               div(
                                                 tags$li("PC1 (First Principal Component) captures the largest share of the data’s variation."),
                                                 tags$li("PC2 (Second Principal Component) captures the next highest amount, and so on.")
                                               ),
                                               p(""),
                                               tags$b("In the IDEA index:"),
                                               p("Only the first principal component (PC1) is used. The weights derived from PC1 are applied to the 15 economic indicators. This produces a single composite index that captures the broadest possible variation across all input series."),
                                             )
                                        )),
                        accordion_panel(title = "⇵ Inflation Expectations",
                                        card(p("Data collected by the University of Michigan Survey of Consumers measures the inflation rate expected by consumers within the next year.")) 
                        ),
                        accordion_panel(title = "⇵ BAA Corporate Bond",
                                        card(p("Moody’s rating of an average investment-grade bond, with AAA being the highest rating. BAA-rated bonds have stable creditworthiness and risk, whereas AAA-rated bonds are associated with the lowest default risk.")) 
                        ),
                        accordion_panel(title = "⇵ 10-Year Treasury, Constant Maturity",
                                        card(p("Refers to the average yield of a Treasury bond at a constant of 10-years until maturity. It is an important indicator due to the fact that it is often a benchmark for other long-term interest rates.")) 
                        ),
                        accordion_panel(title = "⇵ Real Disposable Income",
                                        card(p("Personal income minus personal taxes, adjusted for inflation.")) 
                        ),
                        accordion_panel(title = "⇵ Personal Outlays",
                                        card(p("The sum of personal consumption, interest rate payments, and transfer payments.")) 
                        ),
                        accordion_panel(title = "⇵ Personal Savings Rate",
                                        card(p("Calculated as the percentage of total savings/total disposable income.")) 
                        ),
                      ),
                      div(
                        style = "background-color:#f8f9fa; border:1px solid #dee2e6; padding:20px; border-radius:8px; margin-top:20px;",
                        h3("Explanations"),
                        p("Click below to view detailed explanations."),
                        tags$style(HTML("
                        .accordion-button:hover{cursor: pointer; background-color: #dddfe0 !important;}
                        .accordion-button{background-color: #eeeff0;}
                        .accordion-button:not(.collapsed){background-color: #dddfe0 !important;}
                      ")),
                        accordion_panel(title = "⇵ What is the Census IDEA Dashboard?",
                                        card(p("The Census Bureau’s Index of Economic Activity (IDEA) Dashboard is a weighted combination of 15 primary economic indicators across time, aimed at providing a timely picture of normal or abnormal economic activity."))
                        ),
                        accordion_panel(title = "⇵ How is the IDEA Index calculated?",
                                        card(
                                          p("The IDEA Index values are calculated using the PCA (principal component analysis) method, which assigns weights and creates a single linear combination of the indicators. The indicator data used is seasonally adjusted and standardized to have a comparable scale to one another. For more information, see: "),
                                          a(href = "https://www.census.gov/econ/indicators/econindex/Census_IDEA_Methodology.pdf", "https://www.census.gov/econ/indicators/econindex/Census_IDEA_Methodology.pdf"))
                        ),
                        accordion_panel(title = "⇵ What insight do credit spreads tell us?",
                                        card(p("Credit spreads are the difference in yields between two bonds with similar maturities. The spread tells us how much extra yield is demanded to take on higher risk. In the dashboard, the spread is between the average corporate bond and the default-free Treasury bond. A wider spread indicates that investors demand more compensation for additional risk; in other words, they have a higher perception of credit risk. "))
                        ),
                        accordion_panel(title = "⇵ What insight do inflation expectations tell us?",
                                        card(p("Captures forward-looking consumer sentiment, in contrast to actual inflation, which is calculated based on a percent change from past monthly or quarterly data. Inflation expectations inform consumer behavior such as current spending or saving."))
                        )
                      )
               )
             ),
             div(
               style = "display: flex;
               gap: 40px;
               justify-content: flex-end;
               padding-right: 20px;
               padding-bottom: 20px;
               padding-top: 20px;",
               tags$img(
                 src = "Reveal_Logo_Horizontal.png",
                 height = "40px"
               )
             )
           )
  )
)

# Server ----
server = function(input, output, session) {
  
  # Render IDEA plot
  ideaDashboardServer("idea")
  
  # Render inflation expectations plot
  inf <- get_inf()
  dateRange_inf <- reactive({
    inf %>%
      filter(date >= input$dateRange[1] & date <= input$dateRange[2])
  })
  output$infPlot <- renderPlotly({
    filteredInf <- dateRange_inf()
    render_infPlot(filteredInf,input$dateRange)
  })
  
  # Render credit spread plot
  credit <- get_credit()
  selected_credit <- reactive({
    credit <- credit %>%
      filter(date >= input$dateRange[1] & date<= input$dateRange[2])
    
    if (input$y == FALSE) {
      credit[,c("date","DBAA","DGS10")]
    }
    else {
      credit[,c("date","spread10Y")]
    }
  })
  output$creditPlot <- renderPlotly({
    filteredCredit <- selected_credit()
    render_creditPlot(filteredCredit,input$dateRange,input$y)
  })
  
  # Render unemployment rate plot 
  unemprte <- get_unemprte()
  dateRange_unemprte <- reactive({
    unemprte %>%
      filter(date >= input$dateRange[1] & date <= input$dateRange[2])
    
    if (!is.null(input$unemprte_filter) & length(input$unemprte_filter) == 1) {
      selected_data <- demographic_filters[[input$unemprte_filter]]
      filtered_data <- unemprte[,c("date","Total",selected_data)]
    }
    else {
      filtered_data <- unemprte[,c("date","Total")]
    }
  })
  
  output$eduLevelNote <- renderUI({
    if (input$unemprte_filter == "Education Level") {
      tags$p( "Note: Unemployment data by education level is taken from the adult US population 25 years and over.",
              style = "margin-top: 0px; margin-bottom: 0px; font-size: 13px;"
      )
    } else {
      return(NULL)
    }
  })
  
  output$unemprtePlot <- renderPlotly({
    filteredUnemprte <- dateRange_unemprte()
    render_unemprtePlot(filteredUnemprte,input$dateRange)
  })
  
  # Render real disposable income plot
  rdi <- get_rdi()
  dateRange_rdi <- reactive({
    rdi <- rdi %>%
      filter(date >= input$dateRange[1] & date <= input$dateRange[2])
  })
  output$rdiPlot <- renderPlotly({
    filteredRdi <- dateRange_rdi()
    render_rdiPlot(filteredRdi,input$dateRange)
  })
  
  # Render income distribution plot
  income <- get_income()
  active_filter <- reactiveVal("1Yr")
  observeEvent(input$btn_6m, {
    active_filter("6m")
  })
  observeEvent(input$btn_1Yr, {
    active_filter("1Yr")
  })
  observeEvent(input$btn_all, {
    active_filter("All")
  })
  
  dateRange_income <- reactive({
    income <- income %>%
      filter(date >= input$dateRange[1] & date <= input$dateRange[2])
    
    selected_filter <- active_filter()
    if (selected_filter == "6m"){
      income <- income %>%
        filter(date >= (input$dateRange[2] %m-% months(6)) & date <= input$dateRange[2])
    } else if (selected_filter == "1Yr"){
      income <- income %>%
        filter(date >= (input$dateRange[2] %m-% months(12)) & date <= input$dateRange[2])
    } else if (selected_filter == "All"){
      income
    }
    
  })
  output$incomePlot <- renderPlotly({
    filteredIncome <- dateRange_income()
    render_incomePlot(filteredIncome)
  })
  
}

# Run app ----
shinyApp(ui, server)