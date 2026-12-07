
library(shiny)
library(bslib)
library(gapminder)
library(DT)
library(tidyverse)

ui <- fluidPage(
  
  sidebarLayout(
    sidebarPanel(
      
      #sidebar for Filter Data and Summary statistics 
      conditionalPanel(
        condition = 
      "input.main_tabs == 'Filter Data' || input.main_tabs == 'Summary statistics'",
      
      selectizeInput(
        inputId = "continent", 
        label  = "continent",
        choices = unique(gapminder$continent),
        selected = "All"
      ),
      selectizeInput(
        inputId = "groups", 
        label= "Group by", 
        choices = names(gapminder),
        multiple = TRUE,
        options = list(
          placeholder = "Select grouping variables..."
        )
      ),
      selectizeInput(
        inputId = "variables",
        label = "variables",
        choices = names(gapminder),
        multiple = T,
        options = list(
          placeholder = "Select variable"
        )
      )
   ),
   #separate sidebar for ranking
   conditionalPanel(
     condition = "input.main_tabs == 'Ranking'",
     h4("Ranking options"),
     
     selectizeInput(
       inputId = "ranking_method",
       label = "Ranking",
       choices = c(
         "min_rank",
         "dense_rank",
         "row_number",
         "percent_rank",
         "cume_dist",
         "ntile"
       ),
       options = list(
         placeholder = "Select ranking method"
       )
     ),
     selectizeInput(
       inputId = "ranking_variable",
       label = "variables",
       choices = names(gapminder),
       multiple = F,
       options = list(
         placeholder = "Select variable"
       )
     ),
     selectizeInput(
       inputId = "ranking_groups", 
       label= "Group by", 
       choices = names(gapminder),
       multiple = TRUE,
       options = list(
         placeholder = "Select grouping variables..."
       )
     ),
     selectizeInput(
       inputId = "ranking_direction",
       label = "Direction",
       choices = c( "descending","ascending"),
       options = list(
         placeholder = "rank in ascending or descending.."
       )
     )
    ),
   conditionalPanel(
     condition = "input.main_tabs == 'window functions' ",
     h4("Window Function Explorer"),
     
     #window category
     selectInput(
       inputId = "window_category",
       label = "Window function category",
       choices = c(
         "Ranking",
         "Lag/Lead",
         "Growth",
         "Cumulative",
         "Rolling",
         "Comparison"
       )
     ),
     hr(),
     h4("Window options"),
     selectizeInput(
       inputId = "window_var",
       label = "variable",
       choices = c(
         "lifeExp",
         "pop",
         "gdpPercap"
       ),
       selected = "lifeExp"
     ),
     selectizeInput(
       "window_groups",
       "Group_by",
       choices = names(gapminder),
       selected = "year"
     )
   ),
   
   #Lag and Leads controls 
   conditionalPanel(
     condition = "
     input.window.category == 'Lag/Lead'",
     h4("Offset options"),
     selectInput(
       "offset_method",
       "offset_method",
       choices = c('lag', 'lead')
     ),
     numericInput(
       "offset_n",
       "Number of observations",
       value = 1,
       min = 1
     )
   ),
   
   #Growth controls 
   conditionalPanel(
     condition = "input.window_category == 'Growth'",
     h4("Growth options"),
     
     selectInput(
       "growth_method",
       "Growth calculations",
       choices = c(
         "Absolute change",
         "Percentage change",
         "Annualized growth"
       )
     )
   ),
   
   #Cumualtive controls 
   conditionalPanel(
     condition = "input.window_category == 'Cumulative'",
     
     h4("Cumulative options"),
     selectInput(
       "cumulative_method",
       "Calculation",
       choices = c(
         "Cumulative sum",
         "Cumulative mean",
         "Cumulative minimum",
         "Cumulative maximum"
       )
     )
   ),
   
   #Rolling controls 
   conditionalPanel(
     condition = "input.window_category == 'Rolling'",
     h4("Rolling options"),
     
     selectInput(
       "rolling_method",
       "Calculation",
       choices = c(
         "Rolling mean",
         "Rolling median",
         "Rolling standard deviation",
         "Rolling maximum",
         "Rolling minimum"
       )
     ),
     
     numericInput(
       "rolling_window",
       "Window size",
       value = 3,
       min = 2
     )
   ),
   
   #comparison controls
   conditionalPanel(
     condition = "input.window_category == 'Comparison'",
     h4("Comparison controls"),
     
     selectInput(
       "comparison_method",
       "comparison method",
       choices = c(
         "Group mean",
         "Group median",
         "Group standard deviation",
         "Z-score",
         "Difference from group mean"
       )
     )
   )
   
  ),

    mainPanel(
      tabsetPanel(
        id = "main_tabs",
        #tabpanel for filter data
        tabPanel(
          "Filter Data",
          DTOutput("data_filtbycont"),
          
          h4("Variable information"),
          DTOutput("variable_info_filt")
        ),
        
        #tabpanel for summary statistics 
        tabPanel(
          "Summary statistics",
          DTOutput("data_groups"),
          
          h4("Variable information"),
          DTOutput("variable_info_summary")
        ),
        
        #tabpanel for ranking
        tabPanel(
          "Ranking",
          h4("Ranking Results"),
          DTOutput("ranking_table")
        ),
        tabPanel(
          "window Functions",
          h3("Window functions explorer"),
          tabsetPanel(
            id = "window_tabs",
            
            tabPanel(
              "Lag/Lead",
              br(),
              DTOutput("offset_table")
            ),
            
            tabPanel(
              "Growth",
              br(),
              DTOutput("growth_table")
            ),
            
            tabPanel(
              "Cumulative",
              br(),
              DTOutput("cumulative_table")
            ),
            
            tabPanel(
              "Rolling",
              br(),
              DTOutput("rolling_table")
            ),
            
            tabPanel(
              "Comparison",
              br(),
              DTOutput("comparison_table")
            )
          )
          
          
        )
        
        )
      )
    )
  )


  
server <- function(input, output, session) {
  
  #reactive for filter data
  filtered_data<- reactive({
    req(input$continent)
    dplyr::filter(gapminder,continent == input$continent)
    })
  
  
  #reactive for summary statistics 
  grouped_stats <- reactive({
    
    req(
      length(input$groups) > 0 | 
      length(input$variables) > 0
    )
    
    #check groups sizes only when groups are selected.
    #i was runnnig into a problem of groups having 1 observation
    if(length(input$groups) > 0){
    group_sizes <- gapminder |> 
      group_by(across(all_of(input$groups))) |> 
      summarise(
        n = n(),
        .groups = "drop"
      )
    
    #validate 
    validate(
      need(
        all(group_sizes$n > 1),
        paste(
          "Insufficient observations per group,",
          "Your selected grouping variables create groups",
          "only one observation.",
          "Please select fewer grouping or choose variables",
          "that produce larger groups to calculate",
          "meaningful summary statistics"
        )
      )
    )
    }
    
    #when variables are not selected omit vars from function call
    if(length(input$variables) == 0L){
      perform_moct(
        data = gapminder,
        groups = input$groups
      )
    }else{
     perform_moct(
      gapminder,
      vars = input$variables,
      groups = input$groups
      )
    }
    })
    
ranking_reactive <- reactive({
  
  req(input$ranking_method)
  req(input$ranking_variable)
  
  if(length(input$groups) > 0){
    group_sizes <- gapminder |> 
      group_by(across(all_of(input$groups))) |> 
      summarise(
        n = n(),
        .groups = "drop"
      )
    
    #validate 
    validate(
      need(
        all(group_sizes$n > 1),
        paste(
          "Insufficient observations per group,",
          "Your selected grouping variables create groups",
          "only one observation.",
          "Please select fewer grouping or choose variables",
          "that produce larger groups to calculate",
          "meaningful summary statistics"
        )
      )
    )
  }
 rank_data(gapminder, 
           input$ranking_variable,
           groups = input$ranking_groups,
           method = input$ranking_method,
           direction = input$ranking_direction,
           n = 4,
           output = "rank"
           )
})
  
    
  output$data_filtbycont <- renderDT({
    req(input$continent)
    
    DT::datatable(
      filtered_data(),
      options = list(pageLength = 6),
      rownames = F
    )
  })
  
  output$data_groups <- renderDT({
    
    req(grouped_stats())
    grouped_stats() |> 
    pivot_longer(
      cols= -all_of(input$groups),
      names_to = c("variable", ".value"),
      names_sep = "_",
      values_to = "value"
    ) |> 
      DT::datatable(
        options = list(pageLength = 6),
        rownames = FALSE
      )
  })
  
  output$variable_info_filt <- renderDT({
    variable_info(gapminder) |> 
      DT::datatable(
        options = list(pageLength = 5,
                       scrollX  = T
        ),
        rownames = F
      )
  })
  
  output$variable_info_summary <- renderDT({
    variable_info(gapminder) |> 
      DT::datatable(
        options = list(pageLength = 5,
                       scrollX  = T
        ),
        rownames = F
      )
  })
  
  output$ranking_table <- renderDT({
    DT::datatable(
      ranking_reactive(),
      options = list(pageLength = 6),
      rownames = F
    )
  })
}

shinyApp(ui, server)
