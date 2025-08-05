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
  
  ##### non sequentially: phase 1: insertion #####
  
  # append new points to old points
  updated_data <- rbind(updated_data, new) 
  no_new <- nrow(updated_data) # how many points now 
  no_old <- no_new - nrow(new) # how many points previously 
  
  # new distances between points & update matrix of reach-distances
  # adjustments based on impact of new point made later  
  updated_rds <- distances <- as.matrix(dist(updated_data))
  
  # retrieve/update knns and k-distances for all points
  knn_results <- get.knnx(data = updated_data, 
                          query = updated_data, 
                          k = minpts + 1) 
  updated_knns <- knn_results$nn.index[ , -1] # store knns
  updated_kds <- knn_results$nn.dist[ , minpts + 1] # store kds 
  
  
  ##### phase 2: corrections #####
  
  # find all reverse neighbours of new points 
  # ie rows of knn that have index of new points in them 
  # [ ,1] is to get first column of result (row-column)
  # unique to find unique rows, sort to get in order  
  rknns <- sort(unique(which(matrix(updated_knns %in% ((no_old + 1):no_new), dim(updated_knns)), arr.ind = T)[ ,1]))
  
  # k-distances have already been updated 
  
  # updating reach-distances for all rknns and points in their neighbourhood
  #   HERE: MAKE MORE EFFICIENT IN FUTURE 
  update_rd <- rknns 
  for (i in update_rd) {
    neighs <- updated_knns[i, ]
    for (j in neighs) {
      updated_rds[j, i] <- updated_kds[i]
      if (i %in% updated_knns[j, ]) {
        update_rd <- c(update_rd, j)
      }
    }
  }
  
  print(updated_rds)
  
  print("here")
  
  
  # sequentially insert each new point and adjust LOFs
  for (i in 1:nrow(new)) {
    
    ### part 1: insert new point ### 
    
    # append new data point to previous points 
    #updated_data <- rbind(updated_data, matrix(new[i, ], nrow = 1))
    #index <- nrow(updated_data) # label new point 
    # new distances between points 
    #distances <- as.matrix(dist(updated_data))
    
    # retrieve k-nearest neighbours and k-distance of point  
    # knn_results <- get.knnx(data = updated_data, 
                            # query = matrix(new[i, ], nrow = 1), 
                            # k = minpts + 1) # one row results
    # k-distance of new point, append to k-distances 
    # updated_kds[index] <- knn_results$nn.dist[minpts + 1]
    # k-nearest neighbours of point, append to neighbours 
    # updated_knns <- rbind(updated_knns, knn_results$nn.index[-1])
    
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
    #print(dim(as.matrix(dist(previous$points))))
    #print(index)
    #print(as.matrix(dist(previous$points))[,index])
    #rnns <- which(as.matrix(dist(previous$points))[,index] != distances[,index])
    #print(rnns)
    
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
