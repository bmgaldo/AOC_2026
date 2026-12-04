
# tests
# input = "roygbv" # 11
# input = "vbgyor" # 30
# input = "vvvvvv" # 35
# input = "vrvbvg" 33
# input = "groovyyoyo" 55
# input = "roygbvroygbvroygbv" 103

input <- read.csv("day_02/input/input.txt", header = FALSE) |>
 as.character()

# R idiosyncrasy, turn a singular string to a vector of characters
input_vec = input |> strsplit(split = "") |> unlist()

# PART 1 
start_point = "r"
# append starting point to seq
input_vec = c(start_point, input_vec)

count_number_of_steps = function(start,end){
  roygbv = c("r","o","y","g","b","v")
  start_idx = which(roygbv == start)
  end_idx = which(roygbv == end)
  if( start_idx >= end_idx){
    appended_vec = c(roygbv[start_idx:6], roygbv[1:end_idx])
  } else {
    appended_vec = c(roygbv[start_idx:end_idx])
  }
  distance_traveled = length(appended_vec) - 1
  return(distance_traveled)
}


calc_total_distance = function(instructions){
  n = length(instructions)
  total_dist = 0
  for(i in 1:(n-1)){
    total_dist = total_dist + 
      count_number_of_steps(instructions[i],instructions[i+1])
  }
  return(total_dist)
}

calc_total_distance(input_vec) |>
  print()

# PART 2
dictionary = data.frame(number = c(7,2:6), 
           color = c("r","o","y","g","b","v"))

result = data.frame(color = input_vec) |> 
  dplyr::left_join(dictionary,by="color") |> 
  dplyr::arrange(desc(number)) |> 
  dplyr::pull(color) |> 
  calc_total_distance()

print(result)
  