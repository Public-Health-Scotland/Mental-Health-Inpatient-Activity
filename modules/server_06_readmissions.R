#* Readmissions server   

# This tab will have two charts: one bar chart and one line chart.
# They both utilise the same dataset.
# The bar chart allows you to compare the readmission percentages of...
# multiple HBs in a single fyear, whereas the line chart shows you a time...
# trend of the readmission percentages of a single HB (or multiple HBs, but...
# that's up to the user).
# Both graphs allow the user to compare the HB percentage against the...
# Scotland percentage.

# [ Graph 1 - Health Board bar chart ] ----

# Filter the dataset according to the user's selections in the filters...
# SELECT FINANCIAL YEAR and SELECT MEASURE.

## Reactive chart data ----
readm_bar_chart_subset <- reactive({
  readmissions %>% 
    filter(fyear %in% input$readmissions_financial_year 
           & measure %in% input$readmissions_measure_type)
})

## Bar chart creation ----
output$readm_bar_chart <- renderPlotly({
  
  ### Tooltip hover text ----
  # Create the tooltip, i.e., insert the text that the users see when...
  # they hover their mouse over a bar in the chart.
  # E.g.:
  # "Treatment specialty: Psychiatric"
  # "Financial year: 2019/2020"
  # "Location of treatment: Scotland"
  # "Percentage readmissions within 28 days: XX"
  tooltip_readm_bar_chart <- paste0("Treatment specialty: ",
                                    readm_bar_chart_subset()$dataset,
                                    "<br>",
                                    "Financial year: ",
                                    readm_bar_chart_subset()$fyear, 
                                    "<br>",
                                    "Location of treatment: ", 
                                    readm_bar_chart_subset()$treatment_location, 
                                    "<br>",
                                    input$readmissions_measure_type, ": ",
                                    readm_bar_chart_subset()$value)
  
  ### Bar chart aesthetics and functionality ----
  plot_ly(data = readm_bar_chart_subset(),
          
          # Define axis variables
          x = ~treatment_location, 
          y = ~value,
          # Set bar colours, with the Scotland bar as a distinct colour
          marker = list(
            color = ifelse(
              readm_bar_chart_subset()$treatment_location == "Scotland",
              "#004785", "#4CBEED"
            )
          ),
          hovertext = tooltip_readm_bar_chart, 
          hoverinfo = "text",
          
          type = 'bar', 
          width = 1000, 
          height = 600) %>%
    
    layout(
      #### Dynamic graph title----
      title = paste0("<b>",
                     input$readmissions_measure_type,
                     "<br>",
                     "for psychiatric specialties in ",
                     input$readmissions_financial_year,
                     ", ",
                     "by location of treatment",
                     "</b>"),
      separators = ".",
      
      #### Y axis ----
      yaxis = list(
             exponentformat = "none",
             separatethousands = TRUE,
             # Fix range of y axis to 0 at lower end and calc upper end to be 10% greater than max number
             range = c(0, max(readm_bar_chart_subset()$value, na.rm = TRUE) * 1.1),
             # Reactive y axis title based on user selection in measure dropdown
             title = list(
               text = input$readmissions_measure_type,
               # Define space between axis labels and axis title
               standoff = 15
             ),
             automargin = TRUE,
             showline = TRUE, 
             ticks = "outside"
           ),
           
      #### X axis ----
      xaxis = list(
             # Tick angle prevents HB names overlapping each other
             tickangle = -25,
             title = list(
               # font = list(size = 13),
               text = "Location of treatment",
               standoff = 15
               ),
             automargin = TRUE,
             showline = TRUE, 
             ticks = "outside"),
      
      # Set the graph margins and font sizes.
      margin = list(l = 100, r = 10, b = 200, t = 70),
      font = list(size = 13),
           
           
           # No legend is needed to understand this graph, so remove it.
           showlegend = FALSE) %>%
    
    # Remove any buttons we don't plan to use from the plotly toolbar.
    config(displayModeBar = TRUE,
           modeBarButtonsToRemove = list('select2d', 'lasso2d', 
                                         # 'zoomIn2d', 'zoomOut2d', 'autoScale2d', 
                                         'toggleSpikelines', 
                                         'hoverCompareCartesian', 
                                         'hoverClosestCartesian'), 
           displaylogo = F, editable = F)
  
}) # End of bar chart creation

## Table under graph 1 data ----
# This subset "feeds" the table that appears under the bar chart.
# Select the columns you need for the table and use arrange() to sort the...
# data however you like (optional).
first_table_readm <- reactive({
  readmissions %>% 
    filter(fyear %in% input$readmissions_financial_year 
           & measure %in% input$readmissions_measure_type) %>% 
    select(dataset, fyear, treatment_location, value) %>%
    arrange(fyear, treatment_location)
})

## Create table ----
output$first_readm_table <- renderDataTable({
  datatable(first_table_readm(), 
            style = 'bootstrap', 
            class = 'table-bordered table-condensed', 
            rownames = FALSE, 
            options = list(pageLength = 16, autoWidth = TRUE, dom = 'tip'), 
            colnames = c("Treatment specialty", "Financial year", 
                         "Location of treatment", 
                         input$readmissions_measure_type))
})

## Data download button ----
# Finally, insert a download button for downloading the table as a .csv file.
output$first_download_readmissions <- downloadHandler(
  filename = 'readmission_data_chart_one.csv',
  content = function(file) {
    write.table(first_table_readm(), 
                file, 
                row.names = FALSE, 
                col.names = c("Treatment specialty", "Financial year", 
                              "Location of treatment", 
                              input$readmissions_measure_type), 
                sep = ",")
  }
)

# [ Graph 2 - Single HB timeline] ----


## Reactive chart data ----

# Filter the readmissions basefile according to the user's selections
readm_line_chart_subset <- reactive({
  readmissions %>% 
    filter(treatment_location %in% input$readmissions_location 
           & measure %in% input$readmissions_measure_type_two) %>%
    # Drop unused levels from factos. Will be matching colours to factor levels
    droplevels
})

## Line chart creation ----
output$readm_line_chart <- renderPlotly({

  ### Tooltip hover text ----
  # E.g.:
  # "Treatment specialty: Psychiatric"
  # "Financial year: 2019/2020"
  # "Location of treatment: Scotland"
  # "Percentage readmissions within 28 days: XX"
  tooltip_readm_line_chart <- paste0("Treatment specialty: ",
                                     readm_line_chart_subset()$dataset,
                                     "<br>", 
                                     "Financial year: ",
                                     readm_line_chart_subset()$fyear, 
                                     "<br>", 
                                     "Location of treatment: ", 
                                     readm_line_chart_subset()$treatment_location, 
                                     "<br>",
                                     input$readmissions_measure_type_two, ": ",
                                     readm_line_chart_subset()$value)
  
  ### Line chart aesthetics and functionality ----
  plot_ly(data = readm_line_chart_subset(),
          
          # Define axis variables
          x = ~fyear, 
          y = ~value,
          
          # Define line colours based on location of treatment
          color = ~treatment_location, 
          # Both colours here are shades of blue for accessibility purposes.
          colors = c("#4CBEED", "#004785", "#4CBEED", "#004785"),
          
          # Tooltip text input
          text = tooltip_readm_line_chart,
          hoverinfo = "text",
          
          # Specify the type of chart you want, in this case a scatter plot,...
          # and set the mode to 'lines+markers' to transform it into a line...
          # chart.
          # Then, set the marker (i.e., dot) size.
          type = 'scatter', mode = 'lines+markers', marker = list(size = 12),
          
          #### Set line aesthetics ----
          # Some line types will be repeated, but we will also be using...
          # symbols (see below), so in the end, it will be clear which line...
          # corresponds to which HB.
          line = list(width = 3),
          linetype = ~treatment_location,
          linetypes = c("solid", "solid", "dot", "dot"),
          
          # Set the symbols for the health boards. 
          symbol = ~treatment_location, 
          symbols = c("square-open", "x", "circle", "diamond"),
          
          # Set the width and height of the graph.
          # The "name" attribute tells plotly which variable to base the...
          # legend labels on. We use a string wrapper, so that only 10...
          # characters are visualised per line. This is meant to deal with...
          # boards with long names, like NHS Greater Glasgow & Clyde.
          width = 1000, height = 600, 
          # Set legend var and chars to show per line
          name = ~str_wrap(treatment_location, 10)) %>%
    
    layout(
      #### Dynamic graph title ----
      title = paste0("<b>", 
                          input$readmissions_measure_type_two,
                          " for psychiatric specialties",
                          "<br>",              
                          "in the period ",
                          first(as.vector(readm_line_chart_subset()$fyear)), 
                          " - ", 
                          last(as.vector(readm_line_chart_subset()$fyear)),
                          ", by financial year and location of treatment",
                          "</b>"),
           separators = ".",
      
      #### Y axis ----
       yaxis = list(
         exponentformat = "none", 
         separatethousands = TRUE,
         # Fix range of y axis to 0 at lower end and calc upper end to be 10% greater than max number
         range = c(0, max(readm_line_chart_subset()$value, na.rm = TRUE) * 1.1),
         # Reactive y axis title based on user selection in measure dropdown
         title = list(
           text = input$readmissions_measure_type_two,
           # Define space between axis labels and axis title
           standoff = 15
         ),
         automargin = TRUE,
         showline = TRUE, 
         ticks = "outside"
       ),
                        
           #              # Fix the range of the y axis.
           #              # Set the lower limit to zero and the upper limit to the...
           #              # largest number visualised plus 10% of this number.
           #              range = c(0, 
           #                        max(readm_line_chart_subset()$value, 
           #                            na.rm = TRUE) * 110 / 100),
           #              
           #              # Create a title for the y axis and make it dynamic.
           #              # Shorten the descriptions of the measures, as they...
           #              # are too long to visualise correctly.
           #              title = paste0(c(
           #                rep("&nbsp;", 20),
           #                if(input$readmissions_measure_type_two == 
           #                   "Percentage readmissions within 28 days")
           #                {print(c("% readmissions within 28d"))}
           #                else{print(c("% readmissions within 133d"))},
           #                rep("&nbsp;", 20),
           #                rep("\n&nbsp;", 3)
           #              ),
           #              collapse = ""),
           #              showline = TRUE, ticks = "outside"
           # ),
      
      #### X axis ----
      xaxis = list(
        # Tick angle prevents fyear text overlapping each other
        tickangle = -45,
        title = list(
          text = "Financial year",
          standoff = 15
        ),
        automargin = TRUE,
        showline = TRUE, 
        ticks = "outside"),
      
        # # angle of tick labels to prevent overlap
        # tickangle = -45,
        # title = list(font = list(size = 13)), paste0(c(rep("&nbsp;", 20),
        #                                                                "<br>",
        #                                                                "<br>",
        #                                                                "Financial year",
        #                                                                rep("&nbsp;", 20),
        #                                                                rep("\n&nbsp;", 3)),
        #                                                              collapse = ""),
        #                 showline = TRUE, 
        #                 ticks = "outside"), 
      
      # Set the margins of the graph.
      margin = list(l = 90, r = 60, b = 170, t = 70),
           
      # Set font sizes for the different elements of the graph.
      font = list(size = 13),
           
      # Add a legend showing the colour, line type and symbol used...
      # for each location of treatment.
      showlegend = TRUE, 
      legend = list(x = 1, 
                    y = 1, 
                    # Set the legend border and legend background colour to white
                    bgcolor = 'rgba(255, 255, 255, 0)', 
                    bordercolor = 'rgba(255, 255, 255, 0)')) %>%
    
    # Remove any unnecessary buttons from the plotly toolbar.
    config(displayModeBar = TRUE,
           modeBarButtonsToRemove = list('select2d', 'lasso2d', 
                                         # 'zoomIn2d', 'zoomOut2d', 'autoScale2d', 
                                         'toggleSpikelines', 
                                         'hoverCompareCartesian', 
                                         'hoverClosestCartesian'), 
           displaylogo = F, editable = F)
  
})

# The following reactive() creates the subset that will be used to populate...
# the table appearing under the line chart.
# Select the columns you need for the table and then sort the table however...
# you like (optional).
second_table_readm <- reactive({
  readmissions %>% 
    filter(treatment_location %in% input$readmissions_location 
           & measure %in% input$readmissions_measure_type_two) %>% 
    select(dataset, fyear, treatment_location, value) %>%
    arrange(fyear, treatment_location)
})

# Create the actual table.
# The name of the last column depends on the user's selection in the...
# SELECT MEASURE filter.
output$second_readm_table <- renderDataTable({
  datatable(second_table_readm(), 
            style = 'bootstrap', 
            class = 'table-bordered table-condensed', 
            rownames = FALSE, 
            options = list(pageLength = 16, autoWidth = TRUE, dom = 'tip'), 
            colnames = c("Treatment specialty", "Financial year", 
                         "Location of treatment", 
                         input$readmissions_measure_type_two))
})

# Add a download button, to allow the user to export the table in...
# .csv format.
output$second_download_readmissions <- downloadHandler(
  filename = 'readmission_data_chart_two.csv',
  content = function(file) {
    write.table(second_table_readm(), 
                file, 
                row.names = FALSE, 
                col.names = c("Treatment specialty", "Financial year", 
                              "Location of treatment", 
                              input$readmissions_measure_type_two), 
                sep = ",")
  }
)