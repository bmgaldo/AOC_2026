require(readr)


# input <- readr::read_delim("day_03/input/test_2_squares.txt", 
#                            delim = "\t", escape_double = FALSE, 
#                            col_names = FALSE, trim_ws = TRUE)

# input <- readr::read_delim("day_03/input/test_5_squares.txt", 
#                            delim = "\t", escape_double = FALSE, 
#                            col_names = FALSE, trim_ws = TRUE)

# input <- readr::read_delim("day_03/input/test_30_squares.txt",
#                            delim = "\t", escape_double = FALSE,
#                            col_names = FALSE, trim_ws = TRUE)


input <- readr::read_delim("day_03/input/input.txt",
                           delim = "\t", escape_double = FALSE,
                           col_names = FALSE, trim_ws = TRUE)


colnames(input) <- "row"

# each line is a element of a list
parsed_input = apply(input,1,function(x)strsplit(x,"")) 
n_rows = length(parsed_input)
n_cols = length(parsed_input[[1]] |> unlist())

# check pivotal assumption
if(length(parsed_input[[1]] |> unlist()) != 
   length(parsed_input[[2]] |> unlist()) ){
  stop("non rectangular matrix, each row does not have same length")
}

# represent input as binary matrix
# 1 if `#` and 0 if `.` 
bin_mat = matrix(0, nrow = n_rows, ncol = n_cols)
for(r in 1:n_rows){
  bin_mat[r , which(parsed_input[[r]]$row == "#") ] <-  1 
}

one_indices = which(bin_mat > 0,arr.ind = TRUE)
n_ones = nrow(one_indices)

n_squares = 0 
for(o in 1:n_ones){
  
  row_idx = one_indices[o,1]
  col_idx = one_indices[o,2]
  
  row_limit = (n_rows-row_idx)
  col_limit = (n_cols-col_idx)
  max_side_length = min(row_limit,col_limit)
  
  if(row_limit > 0 & col_limit > 0){
    for(side_length in 1:max_side_length){
      if(bin_mat[row_idx,col_idx + side_length] == 1){
        if(bin_mat[row_idx + side_length,col_idx ] == 1){
          if(bin_mat[row_idx + side_length , col_idx + side_length ] == 1){
            n_squares = n_squares + 1
          }
        }
      }
    }
  }
}

print(n_squares)
