library(dplyr)

input <- readr::read_csv("day_01/input/input.txt", col_names = FALSE)

input |> 
  table() |> 
  sort(decreasing = TRUE) |> 
  head(3) |> 
  names() |> 
  as.numeric() |> 
  prod()
