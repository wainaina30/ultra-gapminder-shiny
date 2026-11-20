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
  
  #select ranking direction
  x <- if(direction == "descending"){
    #browser()
   desc(.data[[rank_var]])
  }else{
    .data[[rank_var]]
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
