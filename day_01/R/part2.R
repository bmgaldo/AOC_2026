library(dplyr)

input <- readr::read_csv("day_01/input/input.txt", col_names = FALSE)

input |> 
  # count the occurrence of each id
  table() |> 
  # sort them biggest to smallest
  sort(decreasing = FALSE) |> 
  # take top 3
  head(3) |> 
  # get names (the IDs) of each element of the vector of frequencies
  names() |> 
  # string -> numeric type
  as.numeric() |> 
  # product of the vector
  prod()
