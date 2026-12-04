require(readr)

input <- readr::read_delim("day_03/input/square_to_rotate.txt",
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

get_rot_mat=function(theta){
  matrix(c(cos(theta),sin(theta),
           -sin(theta),cos(theta)),nrow=2,byrow=TRUE)
  
  matrix(c(1,0,
           0,-1),byrow = TRUE,nrow=2)
}

rotate_across_central_point = function(coords,theta, 
                                       center=c((n_rows+1)/2,(n_cols+1)/2)){
  R = get_rot_mat(theta)
  # ((x,y) - (x_center,y_center)) %*% R + (x_center,y_center) 
  (coords - center) %*%  R + center
}

# represent input as binary matrix
# 1 if `#` and 0 if `.` 
zero_mat = matrix(0, nrow = n_rows, ncol = n_cols)

bin_mat = zero_mat
for(r in 1:n_rows){
  bin_mat[r , which(parsed_input[[r]]$row == "#") ] <-  1 
}

one_indices = which(bin_mat > 0,arr.ind = TRUE)
n_ones = nrow(one_indices)

n_squares = 0 



bin_mat_use <- zero_mat
bin_mat_use[one_indices_use] <- 1

for(o in 1:n_ones){
  
  row_idx = one_indices_use[o,1]
  col_idx = one_indices_use[o,2]
  
  row_limit = (n_rows-row_idx)
  col_limit = (n_cols-col_idx)
  max_side_length = min(row_limit,col_limit)
  
  # if(row_limit > 0 & col_limit > 0){
  #   for(side_length in 1:max_side_length){
  #     if(bin_mat_use[row_idx,col_idx + side_length] == 1){
  #       if(bin_mat_use[row_idx + side_length,col_idx ] == 1){
  #         if(bin_mat_use[row_idx + side_length , col_idx + side_length ] == 1){
  #           n_squares = n_squares + 1
  #         }
  #       }
  #     }
  #   }
  # }
  
}

print(n_squares)
