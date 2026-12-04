require(readr)

# input <- readr::read_delim("day_03/input/test_5_square_rotate.txt",
#                            delim = "\t", escape_double = FALSE,
#                            col_names = FALSE, trim_ws = TRUE)
# input <- readr::read_delim("day_03/input/test_6_square_rotate.txt",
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

vertices = list()

for(o in 1:n_ones){
  row_idx = one_indices[o,1]
  col_idx = one_indices[o,2]
  
  distances = apply(one_indices,1,function(x)(
    ((x[1] - one_indices[o,1])^2 + (x[2] - one_indices[o,2])^2)
  ))
  
  # a  b
  # c  d
  # a - b must be orthogonal to a - c
  # a - d must be on the identity line
  # mag(a - b) ==  mag(a - c) == mag(c - d)
  
  vector_from_new_origin = one_indices
  for(i in 1:n_ones){
    vector_from_new_origin[i,] = one_indices[i,] - one_indices[o,]
  }
  
  dist_freq = table(distances)
  n_dists <- dist_freq |> length()

  for(dist_idx in 1:n_dists){
    
    if(dist_freq[dist_idx] > 1){
      
      # get all unique combos of vertices b and c
      vertices_bc = which(distances == as.numeric(names(dist_freq[dist_idx])))
      n_verts = length(vertices_bc)
      all_combos = expand.grid(vertices_bc, vertices_bc)
      all_combos = all_combos[all_combos[,1]<all_combos[,2],] # unique-ify
      
      n_combos = nrow(all_combos)
      
      for(c in 1:n_combos){
        
        dotprod = sum(vector_from_new_origin[all_combos[c,1],] * 
                        vector_from_new_origin[all_combos[c,2],])
        # to be a square, a - b must be orthogonal to a - c
        orthogonal = (dotprod == 0)
        
        if(orthogonal){
          # now what is d's coordinate?
          # b - a + c - a  = d - a
          # for a unit square on the upper right quadrant
          # (1,0) - (0,0) + (0,1) - (0,0) = (1,1) - (0,0)
          
          d_minus_a = vector_from_new_origin[all_combos[c,1],] + 
            vector_from_new_origin[all_combos[c,2],]
          d = d_minus_a + one_indices[o,]
          final_test = sum(apply(one_indices,1,function(x) all(x == d)))
          if(final_test){
            
            vertices_for_this_square = c(paste(one_indices[o,],collapse=","),
                                         paste(one_indices[all_combos[c,1],],collapse = ","),
                                         paste(one_indices[all_combos[c,2],],collapse = ","),
                                         paste(d,collapse = ","))
            
            n_non_unique_squares = length(vertices)
            vertices[[n_non_unique_squares+1]] <- vertices_for_this_square
          }
        }
      }
      
    }
    
  }
  
  if(o %% 100 == 0)print(round(o/n_ones*100))
}

n_squares = lapply(vertices,sort) |> unique() |> length()

print(n_squares)
