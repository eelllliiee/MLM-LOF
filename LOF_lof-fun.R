set.seed(575)

library(FNN)
library(dplyr)
library(Rlof)

lof_fun <- function(data, minpts) {
  
  # retrieves k-nearest neighbours including itself 
  knn_results <- get.knnx(data = data, query = data, k = minpts + 1)
  
  # for each point get k-distance neighbourhood 
  knns <- knn_results$nn.index[ , -1] # minus point itself 
  # for each point get k-distance 
  kds <- knn_results$nn.dist[ , minpts + 1] # k-th column of distances(they are in order of smallest to largest)
  
  
  grid <- expand.grid(1:nrow(data), 1:nrow(data))
  print(grid)
  
  
  # for each point get read-distance(p, o) 
  # where o is in the k-distance neighbourhood of p 
  rds <- matrix(rep(0, nrow(data)^2), nrow = nrow(data))
  for (i in 1:nrow(data)) { # for each point 
    for (j in 1:nrow(data)) { # and each point 
      if (i %in% knns[j, ]) { # if the point is in the other point's k-distance neighbourhood
        rd <- kds[j] # then the read-distance is the k-distance of the other point
      } else { # otherwise it's the euclidean distance between the two points 
        rd <- dist(rbind(data[i, ], data[j, ]))
      }
      rds[i, j] <- rd
    }
  }
  
  # for each point get local reachability density 
  lrds <- rep(NA, nrow(data))
  for (i in 1:nrow(data)) { 
    lrds[i] <- mean(rds[i, knns[i, ]])^(-1)
  } # take inverse of mean of reach-distance from the point to each of its k-distance neighbours
  
  # for each point get LOF 
  lofs <- rep(NA, nrow(data))
  for (i in 1:nrow(data)) {
    lofs[i] <- mean(lrds[knns[i, ]])/lrds[i]
  } # take the average local reachability density of every k-distance neighbour of the point, 
    # then divide by the local reachability density of the point 
  
  return(list("neighbours" = knns, 
              "k_distances" = kds, 
              "reach-distances" = rds, 
              "local reachability densities" = lrds, 
              "local outlier factors" = lofs
              )
         )
}

n <- 4
trial_data <- matrix(rnorm(n*2), nrow = n)
# trial_data <- matrix(c(4, 0, 10, 6, 1, 2, 3, 8), nrow = 4)
lof_fun(trial_data, n/2)
lof(trial_data, n/2, cores = 1)

