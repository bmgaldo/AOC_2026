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
  
  # square will have 4 vertices, with adjacent vetrices being equidistnact
  # a b
  # c d
  
  a     <- one_indices[o, ]
  
  diffs_from_a   <- cbind(one_indices[,1] - a[1],one_indices[,2] - a[2])
  # equivalent to setting vertex a as origin
  
  dist_sq <- rowSums(diffs_from_a^2) 
  
  # a - b must be orthogonal to a - c
  # a - d must be on the identity line
  
  # count how frequently square distances occur
  dist_freq = table(dist_sq) 
  # how many unique distances
  n_dists <- dist_freq |> length()
  
  for(dist_idx in 1:n_dists){
    
    if(dist_freq[dist_idx] > 1){
      
      # b and c must be equidistant from a
      # get all unique possible combos of vertices b and c for this distance
      vertices_bc = which(dist_sq == as.numeric(names(dist_freq[dist_idx])))
      
      # this get all permutations
      all_combos = expand.grid(vertices_bc, vertices_bc) 
      
      # unique-ify so we get all combos instead
      all_combos = all_combos[all_combos[,1]<all_combos[,2],] 
      
      n_combos = nrow(all_combos)
      
      for(c in 1:n_combos){
        
        # to be a square, b-a must be orthogonal to c-a
        dotprod = sum(diffs_from_a [all_combos[c,1],] * 
                        diffs_from_a [all_combos[c,2],])
        
        orthogonal = (dotprod == 0)
        
        if(orthogonal){
          # now what is d's coordinate?
          # (b - a) + (c - a)  = (d - a)
          # for example
          # for a unit square on the upper right quadrant
          # (1,0) - (0,0) + (0,1) - (0,0) = (1,1) - (0,0)
          
          # d =  (b - a) + (c - a) + a
          d = diffs_from_a[all_combos[c,1],] + 
            diffs_from_a[all_combos[c,2],] + 
            one_indices[o,]
          
          if(d[1] >= 1 && d[1] <= n_rows && d[2] >= 1 && d[2] <= n_cols){
            d_is_1 =  bin_mat[d[1], d[2]] == 1 
          } else {
            d_is_1 = FALSE
          }
          
          if(d_is_1){
            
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
