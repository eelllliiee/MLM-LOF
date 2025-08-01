library(FNN)
library(dplyr)
library(ggplot2)
library(Rlof)

# incremental local outlier factor algorithm
ilof_fun <- function(previous, new, minpts) {
  
  updated_data <- previous$points # points 
  updated_knns <- previous$neighbours # k-nearest neighbours
  updated_kds <- previous$k_distances # k-distances 
  updated_rds <- previous$`reach-distances` # reach-distances 
  updated_lrds <- previous$`local reachability densities` 
  updated_lofs <- previous$`local outlier factors`
  
  # non sequentially 
  
  
  
  
  
  
  
  # sequentially insert each new point and adjust LOFs
  for (i in 1:nrow(new)) {
    
    ### part 1: insert new point ### 
    
    # append new data point to previous points 
    updated_data <- rbind(updated_data, matrix(new[i, ], nrow = 1))
    index <- nrow(updated_data) # label new point 
    # new distances between points 
    distances <- as.matrix(dist(updated_data))
    
    # retrieve k-nearest neighbours and k-distance of point  
    knn_results <- get.knnx(data = updated_data, 
                            query = matrix(new[i, ], nrow = 1), 
                            k = minpts + 1) # one row results
    # k-distance of new point, append to k-distances 
    updated_kds[index] <- knn_results$nn.dist[minpts + 1]
    # k-nearest neighbours of point, append to neighbours 
    updated_knns <- rbind(updated_knns, knn_results$nn.index[-1])
    
    # find k-distances of nearest neighbours 
    updated_kds[updated_knns[index,]] <- 
      t(apply(distances, 1, 
              sort))[updated_knns[index,], minpts+1]
    
    # get reach-distances of new point to neighbours 
    updated_rds <- distances
    c1 <- rep(nrow(updated_data), ncol(updated_knns)) # points (left)
    c2 <- as.vector(t(updated_knns[nrow(updated_data),])) # points (right) in neighbourhood of left
    neighs <- cbind(c2, c1) # every neighbour combination
    for (i in 1:nrow(neighs)) {
      updated_rds[neighs[i,1], neighs[i,2]] <- updated_kds[neighs[i,2]]
    }
    
    ### part 2: other things to change ###
    
    # find reverse neighbours of new point 
    # (where column of new distance mat is unequal to column of old)
    print(dim(as.matrix(dist(previous$points))))
    print(index)
    print(as.matrix(dist(previous$points))[,index])
    rnns <- which(as.matrix(dist(previous$points))[,index] != distances[,index])
    print(rnns)
    
  }
  
  return(list("points" = updated_data, 
              "neighbours" = updated_knns,
              "k_distances" = updated_kds,
              "reach-distances" = updated_rds))
}

trial_data <- matrix(c(4, 0, 10, 6, 1, 2, 3, 8), nrow = 4)
old <- lof_fun(trial_data, 2)
new <- matrix(c(5, 7, 5, 7), nrow = 2)

ilof_fun(old, new, 2)
