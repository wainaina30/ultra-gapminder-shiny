library(gapminder)
library(tidyverse)
library(rlang)
library(shiny)
library(bslib)
library(slider)

rank_data <- function(data, rank_var, groups = character(), method = "min_rank",
                      direction = "descending", n = 4, output = "rank"){
  #validate data, must be tibble or data frame
  if(!is.data.frame(data)){
    stop("Data must be data frame or tibble")
  }
  #validate ranking variables
  if(!is.character(rank_var) || length(rank_var) != 1 || is.na(rank_var) ||
     !rank_var %in% names(data)){
    stop("Ranking variable must be one valid column supplied as a character string")
  }
  #validate grouping variables
  if(is.null(groups)){
    groups <- character()
  }
  if(!is.character(groups)){
    stop("Groups must be supplied as character strings")
  }
  if(anyNA(groups) || any(!groups %in% names(data))){
    stop("One or more grouping variables do not exist in data")
  }
  if(anyDuplicated(groups)){
    stop("Grouping variables must not contain duplicates")
  }
  
  methods <- c(
    "min_rank",
    "dense_rank",
    "row_numnber",
    "percent_rank",
    "cume_dist",
    "ntile"
  )
  method <- match.arg(arg = method, choices = methods)
  
  direction <- match.arg(direction, c("ascending", "descending"))
  
  #validate output column name
  if(!is.character(output) || length(output) != 1 || is.na(output) || 
     !nzchar(output)){
    stop("output must be one empty character string")
  }
  if(method == "ntile"){
    if(length(n) != 1 || is.na(n) || !is.numeric(n) || n < 1 
       || n != as.integer(n))
      stop("n must be a positive whole number for ntile()")
  }
  #Apply grouping if grouping is selected
  if(length(groups) > 0){
    data <- dplyr::group_by(
      data, 
      dplyr::across(dplyr::all_of(groups))
    )
  }
  
  #apply the selected ranking function
  rank_fun <- switch(
    method,
    min_rank = dplyr::min_rank,
    dense_rank = dplyr::dense_rank,
    row_number = dplyr::row_number,
    percent_rank = dplyr::percent_rank,
    cume_dist = dplyr::cume_dist,
    ntile = function(x) dplyr::ntile(x, n = n)
  )
  
  #rank inside data masking mutate function 
  data <- dplyr::mutate(
    data,
    "{output}" := rank_fun(
      if(direction == "descending"){
        dplyr::desc(.data[[rank_var]])
      }else{
        .data[[rank_var]]
      }
    )
  )
  
  #return ungrouped result
  dplyr::ungroup(data)
  
}


offset_fun2 <-function(data, 
                       variable,
                       groups = character(),
                       offset_method = c("lag", "lead"),
                       offset_n = 1
){
  
  offset_method = match.arg(offset_method)
  
  data |> 
    group_by(across(all_of(groups))) |> 
    mutate(
      across(
        .cols = all_of(variable),
        .fns = ~ if(offset_method == "lag"){
          lag(.x, n = offset_n)
        }else{
          lead(.x, n = offset_n)
        }
        ,
        .names = "{.col}_{offset_method}"
      )
    ) |> 
    ungroup()
}


#want this function to perform lag, absolute and relative change
#to the same data, move  across data using across and vapply
growth_data <- function(data,
                        variable,
                        groups = character(),
                        order_by_ = NULL 
){
  #check the variable is selected
  if(missing(variable) || length(variable) == 0){
    stop("Select atleast one the variable")
  }
  
  #Check that the selected variables exist 
  required_cols <- c(variable, groups, order_by_)
  
  if(!all(required_cols %in% names(data))){
    stop("One or more selected columns do not exist")
  }
  
  #check selected columns are numeric 
  if(!all(vapply(data[variable], is.numeric, logical(1)))){
    stop("Growth variables must be numeric")
  }
  
  #Group observations
  result <- data |> 
    group_by(across(all_of(groups)))
  
  #arrange only when order by is supplied
  if(!is.null(order_by_)){
    result <- result |> 
      arrange(
        across(all_of(order_by_)),
        .by_group = TRUE
      )
  }
  
  #calculate growth 
  result |> 
    mutate(
      across(
        all_of(variable),
        list(
          previous = ~lag(.x),
          abs_change = ~ .x - lag(.x),
          relative_change = ~ if_else(
            !is.na(lag(.x)) & lag(.x) != 0,
            (.x - lag(.x)) / lag(.x) * 100,
            NA_real_
          )
        ),
        .names = "{.col}_{.fn}"
      )
    ) |> 
    ungroup()
  
}

#cumulative data
cumulative_data <- function(
    data,
    variable,
    groups = character(),
    order_by_ = NULL,
    method = c("sum", "mean", "max", "min")
){
  #validate method
  method <- match.arg(method)
  
  #validate selected variables
  if(missing(variable) || length(variable) == 0){
    stop("Select atleast one variable")
  }
  
  #check that selected columns exist
  required_cols <- c(variable, groups, order_by_)
  if(!all(required_cols %in% names(data))){
    stop("One or more selected columns must exist")
  }
  
  #check numeric variables
  if(!all(vapply(data[variable], is.numeric, logical(1)))){
    stop("Cumulative variables must be numeric")
  }
  
  #Group observation
  result <- data |> 
    group_by(across(all_of(groups)))
  
  #arrange when order_by_ is supplied 
  if(!is.null(order_by_)){
    result <- result |> 
      arrange(
        across(all_of(order_by_)),
        .by_group = T
      )
  }
  
  cumulative_fun <- switch(
    method,
    sum = cumsum,
    mean = cummean,
    max = cummax,
    min = cummin
  )
  
  result |> 
    mutate(
      across(
        all_of(variable),
        ~cumulative_fun(.x),
        .names = "{.col}_cum_{method}"
      )
    ) |> 
    ungroup()
}

rolling_data <- function(data,
                         variable,
                         groups = character(),
                         order_by_ = NULL,
                         window = 3,
                         method = c(
                           "mean",
                           "median",
                           "sd",
                           "max",
                           "min",
                           "sum"
                         ),
                         complete = TRUE
){
  #validate method
  method <- match.arg(method)
  
  #validate variables
  if(missing(variable) || length(variable) == 0){
    stop("Select atleast one of the variable")
  }
  
  #validate window size 
  if(
    length(window) != 1 ||
    !is.numeric(window) ||
    is.na(window) ||
    !is.finite(window) ||
    window < 1 ||
    window != floor(window)
  ){
    stop("Window must be a positive number")
  }
  
  #check selected columns 
  required_cols <- c(variable, groups, order_by_)
  if(!all(required_cols %in% names(data))){
    stop("One or more selected columns do not exist")
  }
  
  #check numeric  variables
  if(!all(vapply(data[variable], is.numeric, logical(1)))){
    stop("Rolling variables must be numeric")
  }
  
  #Grouped observations 
  result <- data |> 
    group_by(across(all_of(groups)))
  
  #arrange when order_by_ is supplied
  if(!is.null(order_by_)){
    result <- result |>
      arrange(
        across(all_of(order_by_)),
        .by_group = TRUE
      )
  }
  #select rolling calculation
  rolling_fun <- switch(
    method,
    mean = mean,
    median = median,
    sd = sd,
    max = max,
    min = min,
    sum = sum
  )
  #Apply rolling calculations
  result |> 
    mutate(
      across(
        all_of(variable),
        ~ slide_dbl(
          .x,
          ~if(all(complete.cases(.x))){
            rolling_fun(.x)
          }else{
            NA_real_
          },
          .before = window - 1,
          .complete = complete
        ),
        .names = "{.col}_roll_{method}"
        
      )
    ) |> 
    ungroup()
  
}
