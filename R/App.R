
library(shiny)
library(bslib)
library(gapminder)
library(DT)
library(tidyverse)

ui <- fluidPage(
  
  sidebarLayout(
    sidebarPanel(
      
      #sidebar for Data Exploration and Descriptive statistics 
      conditionalPanel(
        condition = 
          "input.main_tabs == 'Data Exploration' || input.main_tabs == 'Descriptive statistics'",
        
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
      
      
      # Sidebar for Window Functions
      conditionalPanel(
        condition = "input.main_tabs == 'window_functions'",
        
        h4("Window Function Explorer"),
        
        # Common settings for all window functions
        selectizeInput(
          "window_var",
          "Variable",
          choices = c("lifeExp", "pop", "gdpPercap"),
          selected = "lifeExp"
        ),
        
        selectizeInput(
          "window_groups",
          "Group by",
          choices = names(gapminder),
          selected = "year",
          multiple = TRUE
        ),
        
        hr(),
        
        # Ranking settings
        conditionalPanel(
          condition = "input.window_tabs == 'ranking'",
          
          h4("Ranking options"),
          
          selectInput(
            "ranking_method",
            "Ranking method",
            choices = c(
              "min_rank",
              "dense_rank",
              "row_number",
              "percent_rank",
              "cume_dist",
              "ntile"
            )
          ),
          
          selectizeInput(
            "ranking_variable",
            "Ranking variable",
            choices = names(gapminder)
          ),
          
          selectizeInput(
            "ranking_groups",
            "Ranking groups",
            choices = names(gapminder),
            multiple = TRUE
          ),
          
          selectInput(
            "ranking_direction",
            "Direction",
            choices = c("descending", "ascending")
          )
        ),
        
        # Lag/Lead settings
        conditionalPanel(
          condition = "input.window_tabs == 'lag_lead'",
          
          h4("Offset options"),
          
          selectInput(
            "offset_method",
            "Offset method",
            choices = c("lag", "lead")
          ),
          
          numericInput(
            "offset_n",
            "Number of observations",
            value = 1,
            min = 1
          )
        ),
        
        # Growth settings
        conditionalPanel(
          condition = "input.window_tabs == 'growth'",
          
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
        
        # Cumulative settings
        conditionalPanel(
          condition = "input.window_tabs == 'cumulative'",
          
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
        
        # Rolling settings
        conditionalPanel(
          condition = "input.window_tabs == 'rolling'",
          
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
        
        # Comparison settings
        conditionalPanel(
          condition = "input.window_tabs == 'comparison'",
          
          h4("Comparison options"),
          
          selectInput(
            "comparison_method",
            "Comparison method",
            choices = c(
              "Group mean",
              "Group median",
              "Group standard deviation",
              "Z-score",
              "Difference from group mean"
            )
          )
        )
      )
      
    ),
    
    mainPanel(
      tabsetPanel(
        id = "main_tabs",
        
        # Data Exploration
        tabPanel(
          "Data Exploration",
          DTOutput("data_filtbycont"),
          h4("Variable information"),
          DTOutput("variable_info_filt")
        ),
        
        # Descriptive statistics
        tabPanel(
          "Descriptive statistics",
          DTOutput("data_groups"),
          h4("Variable information"),
          DTOutput("variable_info_summary")
        ),
        
        # Window Functions
        tabPanel(
          "Window Functions",
          value = "window_functions",
          
          h3("Window Functions Explorer"),
          
          tabsetPanel(
            id = "window_tabs",
            
            tabPanel(
              "Ranking",
              value = "ranking",
              h4("Ranking Results"),
              DTOutput("ranking_table")
            ),
            
            tabPanel(
              "Lag/Lead",
              value = "lag_lead",
              DTOutput("offset_table")
            ),
            
            tabPanel(
              "Growth",
              value = "growth",
              DTOutput("growth_table")
            ),
            
            tabPanel(
              "Cumulative",
              value = "cumulative",
              DTOutput("cumulative_table")
            ),
            
            tabPanel(
              "Rolling",
              value = "rolling",
              DTOutput("rolling_table")
            ),
            
            tabPanel(
              "Comparison",
              value = "comparison",
              DTOutput("comparison_table")
            )
          )
        )
      )
    )
  )
)



  
server <- function(input, output, session) {
  
  #reactive for Data Exploration
  filtered_data<- reactive({
    req(input$continent)
    dplyr::filter(gapminder,continent == input$continent)
    })
  
  
  #reactive for Descriptive statistics 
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
          "meaningful Descriptive statistics"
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
          "meaningful Descriptive statistics"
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
