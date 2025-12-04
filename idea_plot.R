library(shiny)
library(httr)
library(readr)
library(dplyr)
library(ggplot2)
library(lubridate)
library(plotly)


update_idea_csv_direct <- function(
    url_index = "https://www.census.gov/econ_index/Index_Values_2025.csv", 
    cache_env = .GlobalEnv, 
    cache_var_name = "index_csv_cached"
) {
  # Read new data directly from URL
  index_csv_new <- readr::read_csv(url_index, show_col_types = FALSE)
  
  # Check if cached version exists
  if (exists(cache_var_name, envir = cache_env)) {
    index_csv_old <- get(cache_var_name, envir = cache_env)
    
    if (ncol(index_csv_old) < ncol(index_csv_new)) {
      new_cols <- setdiff(colnames(index_csv_new), colnames(index_csv_old))
      message("New columns added: ", paste(new_cols, collapse = ", "))
      assign(cache_var_name, index_csv_new, envir = cache_env)
      message("Update detected. Dataset has been updated.")
    } else {
      message("No new version detected. Dataset is up to date.")
    }
    
  } else {
    assign(cache_var_name, index_csv_new, envir = cache_env)
    message("Dataset loaded for the first time.")
  }
  
  return(index_csv_new)
}

## load index data
index_csv <- update_idea_csv_direct()

##  data processing
index_df <- index_csv %>%
  transmute(
    date = as.Date(paste(.[[1]], .[[2]], "01", sep = "-")),
    idea = .[[ncol(.)]]
  ) %>%
  arrange(date)




## function to create shade area in plotly
create_shaded_area = function(ranges, colors, orientation = "horizontal", 
                              x_bounds = NULL, y_bounds = NULL, opacity = 0.5) {
  
  # build list if shape objects
  shapes = mapply(function(bounds, hex) {
    
    # construct an rgba() string by convert the color hex code input
    rgba_color = paste0("rgba(",
                        paste(col2rgb(hex), collapse = ","),
                        ",", opacity, ")")
    if(orientation == "horizontal") {
      
      list(
        type = "rect",  #draw a rectangle shape
        xref = "x",
        yref = "y",
        x0 = if (is.null(x_bounds)) min(index_df$date) else x_bounds[1],
        x1 = if (is.null(x_bounds)) max(index_df$date) else x_bounds[2],
        y0 = bounds[1],
        y1 = bounds[2],
        fillcolor = rgba_color,
        line = list(width = 0)
      )
      
    } else if (orientation == "vertical") {
      list(
        type = "rect",
        xref = "x",
        yref = "paper",
        x0 = bounds[1],
        x1 = bounds[2],
        # shaded region spans the entire height of the plot if not specified
        y0 = if (is.null(y_bounds)) 0 else y_bounds[1],
        y1 = if (is.null(y_bounds)) 1 else y_bounds[2],
        fillcolor = rgba_color,
        line = list(width = 0)
      )
    } else {
      stop("Invalid orientation. Use 'horizontal' or 'vertical'.")
    }
    
  }, bounds = ranges, hex = colors, SIMPLIFY = FALSE)
  
  return(shapes)
}


original_xrange = c(min(index_df$date), max(index_df$date))
original_yrange = c(min(index_df$idea, na.rm = TRUE) - 0.5, 5)

# Standard Deviation Regions
sd_ranges = list(
  c(original_yrange[1], -3),
  c(-3, -2),
  c(-2, -1),
  c(-1, 1),
  c(1, 2),
  c(2, 3),
  c(3, original_yrange[2])
)

### Census theme
#sd_colors = c("#C2ECEA", "#6DC5C1", "#1F817D", "#6DC5C1", "#C2ECEA")

### Reveal theme
sd_colors = c(
  "#e2e8f0",  # beyond -3 SD (new)
  "#c8d4e4",  # -3 to -2
  "#a8b8d0",  # -2 to -1
  "#5a7290",  # -1 to 1
  "#a8b8d0",  # 1 to 2
  "#c8d4e4",  # 2 to 3
  "#e2e8f0"   # beyond +3 SD (new)
)



sd_shapes = create_shaded_area(sd_ranges, sd_colors, orientation = "horizontal")


# Recession Shapes
recession_ranges = list(c(as.Date("2008-01-01"), as.Date("2009-08-01")),
                        c(as.Date("2020-03-01"), as.Date("2020-06-01")))
recession_colors = c("#A0A0A0", "#A0A0A0")

recession_shapes = create_shaded_area(recession_ranges, recession_colors, orientation = "vertical", opacity = 0.3)



# # Standard Deviation Dashed Line
# threshold_lines = lapply(c(-3, -2, -1, 1, 2, 3), function(t) {
#   list(
#     type = "line", xref = "x", yref = "y",
#     x0 = min(index_df$date), x1 = max(index_df$date),
#     y0 = t, y1 = t,
#     line = list(dash = "dot", color = "#1F3864", width = 1)
#   )
# })




# # Shaded Regions for Standard Deviation 
# shade_shapes = function(range, color_hex, opacity) {
#   
#   # construct an rgba() string by convert the color hex code input 
#   rgba_color = paste0("rgba(",
#                        paste(col2rgb(color_hex), collapse = ","),
#                        ",", opacity, ")")
#   
#   list(
#     type = "rect", xref = "x", yref = "y",
#     x0 = min(index_df$date), x1 = max(index_df$date),
#     y0 = range[1], y1 = range[2],
#     fillcolor = rgba_color,
#     line = list(width = 0)
#   )
# 
# }

# sd_shades <- list(
#   shade_shapes(c(-3, -2), "#C2ECEA", 0.5),
#   shade_shapes(c(-2, -1), "#6DC5C1", 0.5),
#   shade_shapes(c(1, 2),  "#6DC5C1", 0.5),
#   shade_shapes(c(2, 3),  "#C2ECEA", 0.5)
# )

# # Recession shapes
# recession_shapes = list(
#   list(type = "rect", xref = "x", yref = "paper",
#        x0 = as.Date("2008-01-01"), x1 = as.Date("2009-08-01"),
#        y0 = 0, y1 = 1,
#        fillcolor = "rgba(160,160,160,0.3)", line = list(width = 0)),
#   list(type = "rect", xref = "x", yref = "paper",
#        x0 = as.Date("2020-03-01"), x1 = as.Date("2020-06-01"),
#        y0 = 0, y1 = 1,
#        fillcolor = "rgba(160,160,160,0.3)", line = list(width = 0))
# )

all_shapes = c(sd_shapes, recession_shapes)

zone1_range = c(1, 2)
zone2_range = c(2, 3)
zone3_range = c(3, Inf)


# build the time series line fig

fig = plot_ly(source = "idea_plot") %>%
  add_trace(
    data = index_df,
    x = ~date,
    y = ~idea,
    type = "scatter",
    mode = "lines",
    line = list(color = "#18324e", width = 2.5),
    name = "IDEA Index",
    hoverinfo = "text",
    text = ~paste0(
      "<span style='font-size:12px;'>", format(date, "%b %Y"), "</span><br>",
      "<b>Index:</b> ", sprintf("%.2f", idea)
    )
  )

# adding the layout
fig = fig %>%
  layout(
    shapes = all_shapes,
    
    #shows the legend on the side
    showlegend = TRUE,
    legend = list(orientation = "v", x = 1.05, y = 1),
    
    xaxis = list(
      title = "Date",
      type = "date",
      showgrid = FALSE,
      range = c(as.Date("2004-08-01"), original_xrange[2]),
      
      # Force tick to start at 2004 and show every 2 years (but it will be static)
      # tick0 = "2006",
      # dtick = "M24",  # 24 months = 2 years
      # tickformat = "%Y",
      
      # dynamic formatting
      tickformatstops = list(
        list(dtickrange = list(NULL, "M1"), value = "%b %Y"),
        list(dtickrange = list("M1", NULL), value = "%Y")
      ),
      
      rangeselector = list(
        buttons = list(
          list(count = 3, label = "3 mo", step = "month", stepmode = "backward"),
          list(count = 6, label = "6 mo", step = "month", stepmode = "backward"),
          list(count = 1, label = "1 yr", step = "year", stepmode = "backward"),
          list(count = 1, label = "YTD", step = "year", stepmode = "todate"),
          list(step = "all")
        )
      ),
      rangeslider = list(
        visible = TRUE,
        range = list(as.character(original_xrange[1]), as.character(original_xrange[2]))
      ),
      showgrid = FALSE,
      fixedrange = FALSE,
      showspikes = TRUE,
      spikemode = "across",
      spikesnap = "cursor",
      spikethickness = 1.0,
      spikedash = "dot",
      spikecolor = "rgb(115,115,115)"
    ),
    yaxis = list(
      title = "Index",
      dtick = 1,
      range = original_yrange, # manually defined 
      showspikes = TRUE,
      spikethickness = 1.0,
      spikedash = "dot",
      spikecolor = "rgb(115,115,115)"
    ),
    hovermode = "closest",
    # hoverlabel = list(
    #   bgcolor = "white",    #  white background
    #   font = list(color = "black")  # black font for contrast
    # ),
    annotations = list(
      list(
        x = as.Date("2008-12-01"), y = 1.0, xref = "x", yref = "paper",
        text = "Great Recession", showarrow = FALSE, font = list(size = 12)
      ),
      list(
        x = as.Date("2020-04-15"), y = 1.0, xref = "x", yref = "paper",
        text = "Covid-19 Recession", showarrow = FALSE, font = list(size = 12)
      )
    )
  ) 

#fig



