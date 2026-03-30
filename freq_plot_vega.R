library(jsonlite)
library(vegawidget)

frequencyPlotVega <- function(series, ci, stn_num, distribution, file_name = NULL) {
  
  # Prepare the data
  bwpeaks <- data.frame(PROB = pp(series, sort = FALSE), FLOW = series)
  
  # Create the base Vega-Lite specification
  vega_spec <- list(
    `$schema` = "https://vega.github.io/schema/vega-lite/v5.json",
    title = list(
      text = paste("Annual Peak Instantaneous Flow\nStation:", stn_num, "- Distribution:", distribution),
      fontSize = 16,
      anchor = "start"
    ),
    width = 600,
    height = 300,
    data = list(
      values = list(
        points_data = bwpeaks,
        confidence_data = ci
      )
    ),
    layer = list(
      # Confidence interval ribbon
      list(
        data = list(values = ci),
        mark = list(
          type = "area",
          fill = "darkgrey",
          fillOpacity = 0.3,
          stroke = NULL
        ),
        encoding = list(
          x = list(
            field = "nonexceed_prob",
            type = "quantitative",
            scale = list(
              type = "log",
              base = 10,
              domain = c(0.091, 0.995)
            ),
            axis = list(
              title = "Return period [yrs]",
              values = c(0.091, 0.2, 0.5, 0.8, 0.9, 0.95, 0.98, 0.99, 0.995),
              labelExpr = "datum.value < 0.1 ? format(1/(1-datum.value), '.1f') : format(1/(1-datum.value), '.0f')"
            )
          ),
          y = list(
            field = "lower",
            type = "quantitative",
            scale = list(
              type = "log",
              base = 10
            ),
            axis = list(
              title = "Discharge (m³/s)"
            )
          ),
          y2 = list(
            field = "upper",
            type = "quantitative"
          )
        )
      ),
      # Fitted line
      list(
        data = list(values = ci),
        mark = list(
          type = "line",
          color = "red",
          strokeWidth = 2
        ),
        encoding = list(
          x = list(
            field = "nonexceed_prob",
            type = "quantitative"
          ),
          y = list(
            field = "true",
            type = "quantitative"
          )
        )
      ),
      # Data points
      list(
        data = list(values = bwpeaks),
        mark = list(
          type = "circle",
          size = 50,
          fill = "black",
          stroke = "white",
          strokeWidth = 1
        ),
        encoding = list(
          x = list(
            field = "PROB",
            type = "quantitative"
          ),
          y = list(
            field = "FLOW",
            type = "quantitative"
          ),
          tooltip = list(
            list(
              field = "PROB",
              type = "quantitative",
              title = "Non-exceedance Probability"
            ),
            list(
              field = "FLOW",
              type = "quantitative",
              title = "Discharge (m³/s)"
            )
          )
        )
      )
    ),
    config = list(
      background = "#f7f7f7",
      axis = list(
        gridColor = "white",
        gridWidth = 1
      )
    )
  )
  
  # Create the vegawidget
  vega_plot <- as_vegaspec(vega_spec)
  
  # Save if file name provided
  if (!is.null(file_name)) {
    # Save as JSON
    json_file <- paste0(tools::file_path_sans_ext(file_name), ".json")
    writeLines(toJSON(vega_spec, auto_unbox = TRUE, pretty = TRUE), json_file)
    
    # Save as HTML (if vegawidget supports it)
    html_file <- paste0(tools::file_path_sans_ext(file_name), ".html")
    vega_plot %>% vw_write_png(paste0(tools::file_path_sans_ext(file_name), ".png"))
  }
  
  return(vega_plot)
}

# Example usage (commented out):
# vega_chart <- frequencyPlotVega(series = i_peak, ci = bst_ci$ci, 
#                                stn_num = stn, distribution = dist, 
#                                file_name = "frequency_plot")
# print(vega_chart)