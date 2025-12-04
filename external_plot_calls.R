## MAIN DASHBOARD: EXTERNAL API AND PLOT CALLS ## 
 # FOR EXTERNAL SECTION #

library(fredr)
library(blsAPI)
library(jsonlite)
library(tidyverse)

fredr_set_key('47dfda844429a5a3907fd3107e4b8108')
myKey = "987c527c84194c50b0c86cf24985ab51"

# BLS unemployment data (NAMED unemprte)
get_unemprte <- function() {
  # Query data
  payload <- list(
    'seriesid' = c('LNS14000000','LNS14000012','LNS14000025','LNS14000026','LNS14000003','LNS14000006','LNS14032183','LNS14000009',
                   'LNS14027659','LNS14027660','LNS14027689','LNS14027662'),
    'startyear' = '2004',
    'endyear' = '2014',
    'registrationKey' = myKey
  )
  response <- blsAPI(payload)
  json <- fromJSON(response)
  
  # Create data frame with only id names and data
  series_df <-json$Results$series
  
  # Create a list of data frames per series name, with date and value
  series_list <- Map(function(id,df){
    df %>%
      mutate(
        value = as.numeric(value),
        month = match(periodName, month.name),
        date = as.Date(paste0(year,"-",month,"-01"))
      ) %>%
      select(date,value) %>%
      rename(!!id := value)
  }, series_df$seriesID, series_df$data)
  
  # Reduce lists into a single data frame and merge by date
  unemp04_14 <- Reduce(function(x,y){
    full_join(x,y,by="date")},
    series_list) %>%
    arrange(date)%>%
    filter(date >= as.Date("2004-08-01"))
  
  # BLS Unemployment Data (2015-2025)
  
  # Query data
  payload <- list(
    'seriesid' = c('LNS14000000','LNS14000012','LNS14000025','LNS14000026','LNS14000003','LNS14000006','LNS14032183','LNS14000009',
                   'LNS14027659','LNS14027660','LNS14027689','LNS14027662'),
    'startyear' = '2015',
    'endyear' = '2025',
    'registrationKey' = myKey
  )
  response <- blsAPI(payload)
  json <- fromJSON(response)
  
  # Create data frame with only id names and data
  series_df <-json$Results$series
  
  # Create a list of data frames per series name, with date and value
  series_list <- Map(function(id,df){
    df %>%
      mutate(
        value = as.numeric(value),
        month = match(periodName, month.name),
        date = as.Date(paste0(year,"-",month,"-01"))
      ) %>%
      select(date,value) %>%
      rename(!!id := value)
  }, series_df$seriesID, series_df$data)
  
  # Reduce lists into a single data frame and merge by date
  unemp15_25 <- Reduce(function(x,y){
    full_join(x,y,by="date")},
    series_list) %>%
    arrange(date) %>%
    filter(date >= as.Date("2004-08-01"))
  
  # BLS Unemployment Data (2004-2025)
  unemprte <- bind_rows(unemp04_14,unemp15_25) %>%
    arrange(date) %>%
    rename(
      'Total' = LNS14000000,
      '16 to 19 years old' = LNS14000012,
      'Men, 20 years and over' = LNS14000025,
      'Women, 20 years and over' = LNS14000026,
      'White' = LNS14000003,
      'Black or African American' = LNS14000006,
      'Asian' = LNS14032183,
      'Hispanic or Latino' = LNS14000009,
      'Less than a High School Diploma' = LNS14027659,
      'High School Graduates, No College' = LNS14027660,
      'Some College or Associate Degree' = LNS14027689,
      'Bachelors Degree and Higher' =  LNS14027662
    )
  
  return(unemprte)

}

get_demographic_filters <- function() {
  demographic_filters <- list(
    "Race" = c("White","Black or African American","Asian","Hispanic or Latino"),
    "Age" = c("16 to 19 years old"),
    "Gender" = c("Men, 20 years and over","Women, 20 years and over"),
    "Education Level" = c("Less than a High School Diploma",
                          "High School Graduates, No College","Some College or Associate Degree",
                          "Bachelors Degree and Higher")
  )
  return(demographic_filters)
}

# Inflation expectations data (NAMED inf)
get_inf <- function() {
  inf <- fredr(
    series_id = "MICH",
    observation_start = as.Date("2004-08-01")
  ) %>%
    rename(MICH = value) %>%
    select(-c('realtime_end','realtime_start','series_id'))
  
  return(inf)
}

# Credit spread data (NAMED credit)
get_credit <- function() {
  # Read BAA Corporate Bond data
  corp <- fredr(
    series_id = "DBAA",
    observation_start = as.Date("2004-08-01")) %>%
    rename(DBAA = value) %>%
    select(-c("realtime_start", "realtime_end", "series_id"))
  
  # Read Treasury 10-Year Constant Maturity data
  trsury <- fredr(
    series_id = "DGS10",
    observation_start = as.Date("2004-08-01") 
  ) %>%
    rename(DGS10 = value) %>%
    select(-c("realtime_start", "realtime_end", "series_id"))
  
  # Merge datasets
  credit <- merge(corp, trsury, by.x = "date", by.y = "date", all = TRUE)
  credit$spread10Y <- (credit$DBAA - credit$DGS10)
  
  return(credit)
}

# Real disposable income data (NAMED rdi and income)
get_rdi <- function() {
  rdi <- fredr(
    series_id = "DSPIC96",
    observation_start = as.Date("2004-08-01"),
    units = "pch"
  ) %>%
    rename(DSPIC96 = value) %>%
    select(-c('realtime_end','realtime_start','series_id'))
  
  return(rdi)
}
get_income <- function() {
  rdi2 <- fredr(
    series_id = "DSPIC96",
    observation_start = as.Date("2004-08-01"),
    units = "pch"
  ) %>%
    rename(DSPIC96 = value) %>%
    select(-realtime_start,-realtime_end,-series_id)
  
  psrte <- fredr(
    series_id = "PSAVERT",
    observation_start = as.Date("2004-08-01")
  ) %>%
    rename(PSAVERT = value) %>%
    select(-realtime_start,-realtime_end,-series_id)
  
  pout <- fredr(
    series_id = "A068RC1",
    observation_start = as.Date("2004-08-01"),
    units = "pch"
  ) %>%
    rename(A068RC1 = value) %>%
    select(-realtime_start,-realtime_end,-series_id)
  
  income <- merge(rdi2,psrte)
  income <- merge(income,pout)
  
  return(income)
}


## PLOT FUNCTIONS ##

# Render inflation expectations plot
render_infPlot <- function(data,dateRange) {
    plot_ly(
      data,
      y = ~MICH,
      name = "Inflation Expectation",
      x = ~date,
      type = "scatter",
      mode = "lines",
      line = list(color = "darkgreen")
    ) %>%
      layout(
        shapes = list(
          list(
            type = "rect",
            x0 = "2007-12-01", x1 = "2009-06-01",
            y0 = 0, y1 = 1,
            xref = "x", yref = "paper",
            fillcolor = "#A8A8A8", opacity = 0.5, line = list(width = 0)
          ),
          list(
            type = "rect",
            x0 = "2020-02-01", x1 = "2020-04-01",
            y0 = 0, y1 = 1,
            xref = "x", yref = "paper",
            fillcolor = "#A8A8A8", opacity = 0.5, line = list(width = 0)
          )
        ),
        yaxis = list(
          title = "Expected Inflation (%)",
          showline = TRUE,
          color = "gray12"),
        xaxis = list(
          title = "Month",
          range = c(dateRange[1],dateRange[2]),
          showline = TRUE,
          color = "gray12",
          showgrid = FALSE)
      )
}

# Render credit spread plot
render_creditPlot <- function(data,dateRange,y) {
  if (y == FALSE) {
    plot_ly(
      data,
      y = ~DBAA,
      name = "BAA Corporate Bond",
      x = ~date,
      type = "scatter",
      mode = "lines"
    ) %>%
      add_trace(
        y = ~DGS10, name = "10-Year Treasury"
      ) %>%
      layout(
        margin = list(
          t = 5,
          b = 5
        ),
        shapes = list(
          list(
            type = "rect",
            x0 = "2007-12-01", x1 = "2009-06-01",
            y0 = 0, y1 = 1,
            xref = "x", yref = "paper",
            fillcolor = "#A8A8A8", opacity = 0.5, line = list(width = 0)
          ),
          list(
            type = "rect",
            x0 = "2020-02-01", x1 = "2020-04-01",
            y0 = 0, y1 = 1,
            xref = "x", yref = "paper",
            fillcolor = "#A8A8A8", opacity = 0.5, line = list(width = 0)
          )
        ),
        yaxis = list(title = "Yield (%)",
                     showline = TRUE,
                     color = "gray12"),
        xaxis = list(
          title = "Date",
          hoverformat = "%B %d, %Y",
          range = c(dateRange[1],dateRange[2]),
          showline = TRUE,
          showgrid = FALSE,
          color = "gray12"
        ),
        hovermode = "x"
      )
  } else {
    plot_ly(
      data,
      x = ~date,
      y = ~spread10Y,
      type = "scatter",
      mode = "lines",
      line = list(color = "#008B8B")
    ) %>%
      layout(
        margin = list(
          t = 5,
          b = 5
        ),
        shapes = list(
          list(
            type = "rect",
            x0 = "2007-12-01", x1 = "2009-06-01",
            y0 = 0, y1 = 1,
            xref = "x", yref = "paper",
            fillcolor = "#A8A8A8", opacity = 0.5, line = list(width = 0)
          ),
          list(
            type = "rect",
            x0 = "2020-02-01", x1 = "2020-04-01",
            y0 = 0, y1 = 1,
            xref = "x", yref = "paper",
            fillcolor = "#A8A8A8", opacity = 0.5, line = list(width = 0)
          )
        ),
        yaxis = list(
          title = "Yield Spread (%)",
          showline = TRUE,
          color = "gray12"),
        xaxis = list(
          title = "Date",
          hoverformat = "%B %d, %Y",
          range = c(dateRange[1],dateRange[2]),
          showline = TRUE,
          color = "gray12",
          showgrid = FALSE)
      )
  }
}

# Render unemployment rate plot
render_unemprtePlot <- function(data,dateRange) {
  p <- plot_ly(data, x = ~date, y = ~Total, type = "scatter", mode = "lines", name = "Total")
  
  series_colors <- c(
    "16 to 19 years old" = "#CDCD00",
    "White" = "#FF6A6A",
    "Black or African American" = "#FF0000",
    "Asian" = "#CD2626",
    "Hispanic or Latino" = "#8B2323",
    "Less than a High School Diploma" = "#FFA54F",
    "High School Graduates, No College" = "#FF8C00",
    "Some College or Associate Degree" = "#CD8500",
    "Bachelors Degree and Higher" = "#8B5A00",
    "Men, 20 years and over" = "#FF00FF",
    "Women, 20 years and over" = "#CD00CD"
  )
  
  if (ncol(data) > 2) {
    for (index in 3:ncol(data)) {
      colname <- colnames(data)[index]
      p <- p %>%
        add_trace(
          y = as.formula(paste0("~`",colname,"`")),
          name = colname,
          visible = "legendonly",
          line = list(color = series_colors[[colname]])
        )
    }
  }
  
    p <- p %>% layout(
      margin = list(
        t = 5,
        b = 5
      ),
      shapes = list(
        list(
          type = "rect",
          x0 = "2007-12-01", x1 = "2009-06-01",
          y0 = 0, y1 = 1,
          xref = "x", yref = "paper",
          fillcolor = "#A8A8A8", opacity = 0.5, line = list(width = 0)
        ),
        list(
          type = "rect",
          x0 = "2020-02-01", x1 = "2020-04-01",
          y0 = 0, y1 = 1,
          xref = "x", yref = "paper",
          fillcolor = "#A8A8A8", opacity = 0.5, line = list(width = 0)
        )
      ),
      yaxis = list(
        title = "Unemployment Rate (%)",
        showline = TRUE,
        color = "gray12"
      ),
      xaxis = list(
        title = "Month",
        showline = TRUE,
        color = "gray12",
        range = c(dateRange[1],dateRange[2]),
        showgrid = FALSE
      ),
      hovermode = "x"
    )
    
    return(p)
}

# Render real disposable income plot
render_rdiPlot <- function(data,dateRange) {
  plot_ly(
    data,
    x = ~date,
    y = ~DSPIC96,
    line = list(color = "#00CDCD"),
    name = "Real Disposable Income",
    type = "scatter",
    mode = "lines"
  ) %>%
    layout(
      shapes = list(
        list(
          type = "rect",
          x0 = "2007-12-01", x1 = "2009-06-01",
          y0 = 0, y1 = 1,
          xref = "x", yref = "paper",
          fillcolor = "#A8A8A8", opacity = 0.5, line = list(width = 0)
        ),
        list(
          type = "rect",
          x0 = "2020-02-01", x1 = "2020-04-01",
          y0 = 0, y1 = 1,
          xref = "x", yref = "paper",
          fillcolor = "#A8A8A8", opacity = 0.5, line = list(width = 0)
        )
      ),
      yaxis = list(title = "Change From Previous Month (%)",
                   showline = TRUE,
                   color = "gray12"),
      xaxis = list(
        title = "Month",
        hoverformat = "%B %d, %Y",
        range = c(dateRange[1],dateRange[2]),
        showline = TRUE,
        showgrid = FALSE,
        color = "gray12"
      ),
      hovermode = "x"
    )
}

# Render income distribution plot
render_incomePlot <- function(data) {
  plot_ly(
    data,
    x = ~date
  ) %>%
    add_bars(
    y = ~DSPIC96,
    name = "Real Disposable Income",
    type = "bar",
    marker = list(color = "#00CDCD")
  ) %>%
    add_trace(y = ~PSAVERT, name = "Personal Savings Rate", type = "scatter", mode = "lines") %>%
    add_bars(y = ~A068RC1, name = "Personal Outlays", marker = list(color = "#68228B")) %>%
    add_trace(y = ~PSAVERT, name = "Personal Savings Rate", type = "scatter", mode = "lines", yaxis = "y2", opacity = 0,
              showlegend = FALSE, hoverinfo = "none") %>%
    add_bars(y = ~A068RC1, name = "Personal Outlays", yaxis = "y2", opacity = 0, showlegend = FALSE,
              hoverinfo = "none") %>%
    add_bars(y = ~DSPIC96, yaxis = "y2", opacity = 0, showlegend = FALSE,
              hoverinfo = "none") %>%
    layout(
      margin = list(
        t = 5,
        b = 5
      ),
      barmode = "group",
      legend = list(
        x = 1.7,
        y = 1,
        xanchor = "right",
        yanchor = "top"
      ),
      xaxis = list(
        title = "Month",
        showgrid = FALSE
      ),
      yaxis = list(
        title = "Change from Previous Month (%)",
        anchor = "x"
      ),
      yaxis2 = list(
        title = "Personal Savings Rate (%)",
        overlaying = "y",
        side = "right",
        anchor = "x",
        rangemode = "tozero",
        showticklabels = TRUE,
        ticks = "outside"
      ),
      hovermode = "x"
    )
}